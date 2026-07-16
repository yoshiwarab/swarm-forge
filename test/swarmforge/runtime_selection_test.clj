(ns swarmforge.runtime-selection-test
  (:require [babashka.fs :as fs]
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
                :roles {"coder" {:role "coder"}}}
               (runtime/read-state root)))
        (runtime/stop! root))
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
        (is (= :integrated (runtime/presentation-mode integrated-root)))
        (is (= :per-role (runtime/presentation-mode per-role-root))))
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
