(ns handoff-daemon
  (:require [babashka.fs :as fs]))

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
  [{:keys [pid-file spawn! warn!]}]
  {:spawn! spawn!
   :alive? #(-> % :proc .isAlive)
   :stop! (fn [process]
            (when (and process (-> process :proc .isAlive))
              (-> process :proc .destroyForcibly)))
   :ready? #(fs/exists? pid-file)
   :sleep! #(Thread/sleep %)
   :attempts 50
   :interval-ms 100
   :warn! warn!})
