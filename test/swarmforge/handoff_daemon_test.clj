(ns swarmforge.handoff-daemon-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.test :refer [deftest is testing]]
            [handoff-daemon :as daemon]))

(defn options [states warnings commands]
  {:spawn! (fn [command]
             (swap! commands conj command)
             {:states (atom (get states command))})
   :alive? #(boolean (first @(:states %)))
   :ready? (fn [] false)
   :sleep! (fn [_])
   :stop! (fn [_])
   :attempts 0
   :interval-ms 0
   :warn! #(swap! warnings conj %)
   :inhibited-command ["systemd-inhibit" "handoffd.bb"]
   :direct-command ["handoffd.bb"]})

(deftest exited-inhibitor-is-not-mistaken-for-daemon-readiness
  (let [warnings (atom [])
        commands (atom [])
        opts (assoc (options {["systemd-inhibit" "handoffd.bb"] [false]
                              ["handoffd.bb"] [true]}
                             warnings commands)
                    :ready? (constantly false))]
    (is (thrown? clojure.lang.ExceptionInfo (daemon/start! opts)))
    (is (= [["systemd-inhibit" "handoffd.bb"] ["handoffd.bb"]] @commands))
    (is (not (empty? @warnings)))))

(deftest inhibitor-access-denied-falls-back-and-direct-launch-succeeds
  (let [warnings (atom [])
        commands (atom [])
        opts (assoc (options {["systemd-inhibit" "handoffd.bb"] [false]
                              ["handoffd.bb"] [true]}
                             warnings commands)
                    :attempts 1
                    :ready? (let [calls (atom 0)]
                              #(>= (swap! calls inc) 2)))]
    (is (false? (:sleep-prevention? (daemon/start! opts))))
    (is (= [["systemd-inhibit" "handoffd.bb"] ["handoffd.bb"]] @commands))
    (is (= 1 (count @warnings)))))

(deftest both-inhibited-and-direct-launch-fail-clearly
  (let [warnings (atom [])
        commands (atom [])
        opts (options {["systemd-inhibit" "handoffd.bb"] [false]
                       ["handoffd.bb"] [false]}
                      warnings commands)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"both sleep-prevented and direct"
                          (daemon/start! opts)))
    (is (= 1 (count @warnings)))))

(deftest detached-process-outlives-its-launch-shell-and-preserves-arguments
  (let [root (fs/create-temp-dir {:prefix "swarmforge-daemon-test."})
        marker (fs/path root "marker with spaces")
        log-file (fs/path root "daemon.log")
        command ["bb" "-e"
                 (str "(spit (first *command-line-args*) "
                      "(second *command-line-args*)) "
                      "(Thread/sleep 30000)")
                 (str marker)
                 "payload with spaces"]
        process (atom nil)]
    (try
      (reset! process (daemon/spawn-detached! log-file command))
      (loop [attempt 0]
        (when (and (< attempt 30) (not (fs/exists? marker)))
          (Thread/sleep 100)
          (recur (inc attempt))))
      (is (= "payload with spaces" (slurp (str marker))))
      (is (daemon/detached-process-alive? @process))
      (finally
        (when @process
          (daemon/stop-detached-process! @process))
        (fs/delete-tree root)))))

(deftest production-options-use-the-detached-process-boundary
  (let [root (fs/create-temp-dir {:prefix "swarmforge-daemon-options-test."})
        marker (fs/path root "ready")
        options (daemon/production-options
                 {:pid-file (fs/path root "handoffd.pid")
                  :log-file (fs/path root "handoffd.log")
                  :warn! (fn [_])})
        process (atom nil)]
    (try
      (reset! process
              ((:spawn! options)
               ["bb" "-e"
                (str "(spit (first *command-line-args*) \"ready\") "
                     "(Thread/sleep 30000)")
                (str marker)]))
      (loop [attempt 0]
        (when (and (< attempt 30) (not (fs/exists? marker)))
          (Thread/sleep 100)
          (recur (inc attempt))))
      (is (fs/exists? marker))
      (is ((:alive? options) @process))
      (finally
        (when @process
          ((:stop! options) @process))
        (fs/delete-tree root)))))

(deftest existing-stop-script-stops-the-detached-handoff-daemon
  (let [root (fs/create-temp-dir {:prefix "swarmforge-daemon-script-test."})
        daemon-script (fs/absolutize
                       (fs/path "swarmforge" "scripts" "handoffd.bb"))
        stop-script (fs/absolutize
                     (fs/path "swarmforge" "scripts"
                              "stop_handoff_daemon.bb"))
        pid-file (fs/path root ".swarmforge" "daemon" "handoffd.pid")
        process-state (atom nil)]
    (try
      (reset! process-state
              (daemon/spawn-detached!
               (fs/path root ".swarmforge" "daemon" "handoffd.log")
               [(str daemon-script) (str root)]))
      (loop [attempt 0]
        (when (and (< attempt 30) (not (fs/exists? pid-file)))
          (Thread/sleep 100)
          (recur (inc attempt))))
      (is (fs/exists? pid-file))
      (process/sh "bb" (str stop-script) (str root))
      (loop [attempt 0]
        (when (and (< attempt 30)
                   (daemon/detached-process-alive? @process-state))
          (Thread/sleep 100)
          (recur (inc attempt))))
      (is (not (daemon/detached-process-alive? @process-state)))
      (is (not (fs/exists? pid-file)))
      (finally
        (when @process-state
          (daemon/stop-detached-process! @process-state))
        (fs/delete-tree root)))))

(deftest stopping-a-detached-process-waits-and-escalates-when-needed
  (let [root (fs/create-temp-dir {:prefix "swarmforge-daemon-stop-test."})
        process-state (daemon/spawn-detached!
                       (fs/path root "daemon.log")
                       ["sh" "-c" "trap '' TERM; while :; do :; done"])]
    (try
      (is (daemon/detached-process-alive? process-state))
      (daemon/stop-detached-process! process-state)
      (is (not (daemon/detached-process-alive? process-state)))
      (finally
        (process/sh {:continue true} "kill" "-KILL" (str (:pid process-state)))
        (fs/delete-tree root)))))
