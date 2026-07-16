(ns runtimes.fake
  (:refer-clojure :exclude [reset!]))

(defonce ^:private log (atom []))

(defn reset! []
  (clojure.core/reset! log []))

(defn operations [] @log)

(defn- record! [& operation]
  (swap! log conj (vec operation)))

(def adapter
  {:start! (fn [project-root _options]
             (record! :start (str project-root))
             "fake-instance")
   :prepare-role! (fn [_project-root _state role-spec]
                    {:role (:role role-spec)})
   :launch-role! (fn [_project-root _state handle command]
                   (record! :start-role (:role handle) command))
   :stop-role! (fn [_project-root _state _handle])
   :role-alive? (fn [_project-root _state handle]
                  (record! :role-alive (:role handle))
                  true)
   :send-line! (fn [_project-root _state handle text]
                 (record! :send-line (:role handle) text))
   :attach-command (fn [_project-root _state handle]
                     (record! :attach (:role handle))
                     (str "fake-attach:" (or (:role handle) "integrated")))
   :stop! (fn [_project-root _state handles]
            (record! :stop (mapv :role handles)))
   :presentation-mode (fn [_project-root _state]
                        (record! :presentation-mode)
                        :integrated)})
