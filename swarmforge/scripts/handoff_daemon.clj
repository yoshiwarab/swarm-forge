(ns handoff-daemon
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]))

(defn detached-process-alive? [{:keys [pid]}]
  (and pid
       (zero? (:exit (process/sh {:continue true}
                                 "kill" "-0" (str pid))))))

(defn- wait-for-detached-process-exit! [process-state]
  (loop [remaining 20]
    (cond
      (not (detached-process-alive? process-state)) true
      (zero? remaining) false
      :else (do
              (Thread/sleep 50)
              (recur (dec remaining))))))

(defn stop-detached-process! [{:keys [pid]}]
  (when pid
    (let [process-state {:pid pid}]
      (process/sh {:continue true} "kill" "-TERM" (str pid))
      (when-not (wait-for-detached-process-exit! process-state)
        (process/sh {:continue true} "kill" "-KILL" (str pid))
        (wait-for-detached-process-exit! process-state))))
  nil)

(defn spawn-detached! [log-file command]
  (when-not (seq command)
    (throw (ex-info "Cannot start an empty detached command" {})))
  (when-let [log-dir (fs/parent log-file)]
    (fs/create-dirs log-dir))
  (let [shell-script (str "log_file=$1; shift; "
                          "nohup \"$@\" </dev/null >>\"$log_file\" 2>&1 & echo $!")
        result (apply process/sh
                      (concat ["sh" "-c" shell-script
                               "swarmforge-handoff-daemon" (str log-file)]
                              command))
        pid (parse-long (str/trim (:out result)))]
    (when-not (and (zero? (:exit result)) pid)
      (throw (ex-info "Failed to start detached handoff daemon process"
                      {:command command :result result})))
    {:pid pid}))

(defn- wait-until-ready!
  [{:keys [alive? ready? sleep! attempts interval-ms]} process]
  (loop [remaining attempts]
    (cond
      (not (alive? process)) false
      (ready?) true
      (zero? remaining) false
      :else (do
              (sleep! interval-ms)
              (recur (dec remaining))))))

(defn- attempt!
  [{:keys [spawn! stop!] :as options} command]
  (try
    (let [process (spawn! command)]
      (if (wait-until-ready! options process)
        process
        (do
          (try
            (stop! process)
            (catch Exception _ nil))
          nil)))
    (catch Exception _ nil)))

(defn start!
  [{:keys [inhibited-command direct-command warn!]
    :as options}]
  (if (seq inhibited-command)
    (if-let [process (attempt! options inhibited-command)]
      {:process process :sleep-prevention? true}
      (do
        (warn! "Sleep prevention failed; retrying the handoff daemon directly.")
        (if-let [process (attempt! options direct-command)]
          {:process process :sleep-prevention? false}
          (throw (ex-info "Handoff daemon failed to become ready after both sleep-prevented and direct launches."
                          {:commands [inhibited-command direct-command]})))))
    (if-let [process (attempt! options direct-command)]
      {:process process :sleep-prevention? false}
      (throw (ex-info "Handoff daemon failed to become ready."
                      {:commands [direct-command]})))))

(defn production-options
  [{:keys [pid-file log-file spawn! alive? stop! warn!]}]
  {:spawn! (or spawn! #(spawn-detached! log-file %))
   :alive? (or alive? detached-process-alive?)
   :stop! (or stop! stop-detached-process!)
   :ready? #(fs/exists? pid-file)
   :sleep! #(Thread/sleep %)
   :attempts 50
   :interval-ms 100
   :warn! warn!})
