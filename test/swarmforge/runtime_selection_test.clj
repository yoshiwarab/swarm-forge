(ns swarmforge.runtime-selection-test
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [runtimes.fake :as fake]
            [swarm-runtime :as runtime]))

(defn tmp-dir []
  (fs/create-temp-dir {:prefix "swarmforge-runtime-selection-test."}))

(deftest runtime-module-exercises-the-complete-interface-through-fake-adapter
  (let [root (tmp-dir)]
    (try
      (fake/reset!)
      (binding [runtime/*adapters* {:fake fake/adapter}]
        (runtime/start! root {:kind :fake})
        (runtime/start-role! root {:role "coder" :session "ignored"} "run coder")
        (is (runtime/role-alive? root "coder"))
        (runtime/send-line! root "coder" "wake up")
        (is (= "fake-attach:coder" (runtime/attach-command root "coder")))
        (is (= "fake-attach:integrated" (runtime/attach-command root nil)))
        (is (= :integrated (runtime/presentation-mode root)))
        (is (= {:version 1
                :kind :fake
                :instance "fake-instance"
                :roles {"coder" {:status :ready
                                  :handle {:role "coder"}}}}
               (runtime/read-state root)))
        (runtime/stop! root)
        (is (not (fs/exists? (fs/path root ".swarmforge/runtime.edn")))))
      (is (= [[:start (str (fs/absolutize root))]
              [:start-role "coder" "run coder"]
              [:role-alive "coder"]
              [:send-line "coder" "wake up"]
              [:attach "coder"]
              [:attach nil]
              [:presentation-mode]
              [:stop ["coder"]]]
             (fake/operations)))
      (finally
        (fs/delete-tree root)))))

(deftest runtime-module-dispatches-both-presentation-modes
  (let [integrated-root (tmp-dir)
        per-role-root (tmp-dir)
        per-role-adapter (assoc fake/adapter
                                :presentation-mode (fn [_root _state] :per-role))]
    (try
      (binding [runtime/*adapters* {:integrated fake/adapter
                                    :per-role per-role-adapter}]
        (runtime/start! integrated-root {:kind :integrated})
        (runtime/start! per-role-root {:kind :per-role})
        (is (= {:mode :integrated
                :rows [{:role nil :session "" :display-name "Runtime"}]
                :watchdog? false}
               (runtime/presentation-plan integrated-root [{:role "coder"}])))
        (is (= {:mode :per-role
                :rows [{:role "coder"}]
                :watchdog? true}
               (runtime/presentation-plan per-role-root [{:role "coder"}]))))
      (finally
        (fs/delete-tree integrated-root)
        (fs/delete-tree per-role-root)))))

(deftest runtime-module-defaults-to-tmux-and-rejects-unknown-runtime
  (is (= :tmux (runtime/selected-kind {})))
  (is (= :tmux (runtime/selected-kind {:kind "tmux"})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Unsupported SwarmForge runtime 'unknown'.*tmux"
                        (runtime/selected-kind {:kind "unknown"}))))

(deftest runtime-state-rejects-unsupported-versions
  (let [root (tmp-dir)]
    (try
      (fs/create-dirs (fs/path root ".swarmforge"))
      (spit (str (fs/path root ".swarmforge/runtime.edn"))
            "{:version 99 :kind :tmux :instance \"x\" :roles {}}")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Unsupported runtime state version 99"
                            (runtime/read-state root)))
      (finally
        (fs/delete-tree root)))))

(deftest default-and-explicit-tmux-selection-write-equivalent-state
  (let [root (tmp-dir)]
    (try
      (binding [runtime/*adapters* {:tmux fake/adapter}
                runtime/*getenv* (constantly nil)]
        (runtime/start! root {})
        (let [default-state (runtime/read-state root)]
          (runtime/start! root {:kind :tmux})
          (is (= default-state (runtime/read-state root)))))
      (finally
        (fs/delete-tree root)))))

(deftest runtime-restart-stops-recorded-roles-before-replacing-state
  (let [root (tmp-dir)]
    (try
      (fake/reset!)
      (binding [runtime/*adapters* {:fake fake/adapter}]
        (runtime/start! root {:kind :fake})
        (runtime/start-role! root {:role "coder"} "run coder")
        (runtime/start! root {:kind :fake}))
      (is (some #{[:stop ["coder"]]} (fake/operations)))
      (is (= {} (:roles (runtime/read-state root))))
      (finally
        (fs/delete-tree root)))))

(deftest failed-role-launch-rolls-back-runtime-and-state
  (let [root (tmp-dir)
        stopped (atom [])
        failing-adapter
        (assoc fake/adapter
               :launch-role! (fn [_root _state _handle _command]
                               (throw (ex-info "launch failed" {})))
               :stop-role! (fn [_root _state handle]
                             (swap! stopped conj handle)))]
    (try
      (binding [runtime/*adapters* {:failing failing-adapter}]
        (runtime/start! root {:kind :failing})
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"launch failed"
                              (runtime/start-role! root {:role "coder"} "run coder")))
        (is (= [{:role "coder"}] @stopped))
        (is (= {} (:roles (runtime/read-state root)))))
      (finally
        (fs/delete-tree root)))))

(deftest failed-role-cleanup-retains-handle-for-later-retry
  (let [root (tmp-dir)
        failing-adapter
        (assoc fake/adapter
               :launch-role! (fn [_root _state _handle _command]
                               (throw (ex-info "launch failed" {})))
               :stop-role! (fn [_root _state _handle]
                             (throw (ex-info "cleanup failed" {}))))]
    (try
      (binding [runtime/*adapters* {:failing failing-adapter}]
        (runtime/start! root {:kind :failing})
        (let [error (try
                      (runtime/start-role! root {:role "coder"} "run coder")
                      nil
                      (catch Exception error error))]
          (is (some? error))
          (is (= "cleanup failed" (-> error ex-data :cleanup-error ex-message))))
        (is (= {:status :cleanup-failed :handle {:role "coder"}}
               (get-in (runtime/read-state root) [:roles "coder"]))))
      (finally
        (fs/delete-tree root)))))

(deftest failed-runtime-replacement-leaves-no-stale-descriptor
  (let [root (tmp-dir)
        failing-adapter (assoc fake/adapter
                               :start! (fn [_root _options]
                                         (throw (ex-info "start failed" {}))))]
    (try
      (fake/reset!)
      (binding [runtime/*adapters* {:fake fake/adapter :failing failing-adapter}]
        (runtime/start! root {:kind :fake})
        (runtime/start-role! root {:role "coder"} "run coder")
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"start failed"
                              (runtime/start! root {:kind :failing}))))
      (is (some #{[:stop ["coder"]]} (fake/operations)))
      (is (not (fs/exists? (fs/path root ".swarmforge/runtime.edn"))))
      (finally
        (fs/delete-tree root)))))

(deftest default-and-explicit-tmux-use-the-same-real-adapter-shape
  (let [default-root (tmp-dir)
        explicit-root (tmp-dir)]
    (try
      (binding [runtime/*getenv* (constantly nil)]
        (runtime/start! default-root {})
        (runtime/start! explicit-root {:kind :tmux}))
      (let [default-state (runtime/read-state default-root)
            explicit-state (runtime/read-state explicit-root)]
        (is (= :tmux (:kind default-state) (:kind explicit-state)))
        (is (= #{} (set (keys (:roles default-state)))
                   (set (keys (:roles explicit-state)))))
        (is (str/starts-with? (:instance default-state) "/tmp/swarmforge-"))
        (is (str/starts-with? (:instance explicit-state) "/tmp/swarmforge-"))
        (is (fs/exists? (fs/path default-root ".swarmforge/tmux-socket")))
        (is (fs/exists? (fs/path explicit-root ".swarmforge/tmux-socket"))))
      (finally
        (fs/delete-tree default-root)
        (fs/delete-tree explicit-root)))))
