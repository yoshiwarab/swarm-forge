(ns runtimes.herdr
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]))

(def minimum-version [0 7 4])
(def ^:dynamic *run-process* process/sh)
(def ^:dynamic *spawn-process* process/sh)
(def ^:dynamic *start-process*
  (fn [& args]
    (let [result (apply *spawn-process*
                        (concat ["sh" "-c"
                                 "nohup \"$@\" </dev/null >/dev/null 2>&1 & echo $!"
                                 "swarmforge-herdr-server"]
                                args))]
      {:pid (parse-long (str/trim (:out result)))})))
(def ^:dynamic *stop-process*
  (fn [{:keys [pid]}]
    (when pid
      (*run-process* {:continue true} "kill" "-TERM" (str pid)))))
(def ^:dynamic *sleep* #(Thread/sleep %))

(defn- sq [value]
  (str "'" (str/replace (str value) #"'" "'\"'\"'") "'"))

(defn session-name [project-root]
  (let [root (str (fs/absolutize (fs/path project-root)))
        crc (java.util.zip.CRC32.)]
    (.update crc (.getBytes root java.nio.charset.StandardCharsets/UTF_8))
    (str "swarmforge-" (.getValue crc))))

(defn- version-parts [output]
  (when-let [[_ major minor patch] (re-find #"(\d+)\.(\d+)\.(\d+)" output)]
    (mapv parse-long [major minor patch])))

(defn check-version! []
  (let [result (*run-process* {:continue true} "herdr" "--version")
        installed (version-parts (str (:out result) (:err result)))]
    (when-not (and (zero? (:exit result)) installed
                   (not (neg? (compare installed minimum-version))))
      (throw (ex-info "The Herdr runtime requires Herdr 0.7.4 or newer"
                      {:minimum minimum-version :installed installed})))
    installed))

(defn- scoped-args [session & args]
  (concat ["herdr" "--session" session] args))

(defn- run-scoped [session & args]
  (apply *run-process* (concat [{:continue true}] (apply scoped-args session args))))

(defn- run-scoped! [session & args]
  (let [result (apply run-scoped session args)]
    (when-not (zero? (:exit result))
      (throw (ex-info (str "Herdr command failed: " (str/join " " args))
                      {:args (vec args) :result result})))
    result))

(defn- parsed [result]
  (json/parse-string (:out result) true))

(defn- server-ready? [session]
  (zero? (:exit (run-scoped session "workspace" "list"))))

(defn- session-already-absent? [result]
  (try
    (let [{:keys [code message]} (get-in (json/parse-string (:err result) true)
                                         [:error])]
      (and (= "session_stop_failed" code)
           (str/includes? message "not running or cannot be reached")))
    (catch Exception _
      false)))

(defn- stop-session! [session]
  (let [args ["session" "stop" session "--json"]
        result (apply run-scoped session args)]
    (when (and (not (zero? (:exit result)))
               (not (session-already-absent? result)))
      (throw (ex-info (str "Herdr command failed: " (str/join " " args))
                      {:args args :result result})))
    nil))

(defn start-session! [project-root session]
  (check-version!)
  (when-not (server-ready? session)
    (let [server-process (apply *start-process* (scoped-args session "server"))]
      (try
        (loop [attempt 0]
          (when-not (server-ready? session)
            (when (>= attempt 49)
              (throw (ex-info "Herdr named session did not become ready"
                              {:session session :project-root (str project-root)})))
            (*sleep* 100)
            (recur (inc attempt))))
        (catch Exception error
          (run-scoped session "session" "stop" session "--json")
          (*stop-process* server-process)
          (throw error)))))
  session)

(defn- pane-handle [pane]
  (cond-> {:workspace-id (:workspace_id pane)
           :pane-id (:pane_id pane)
           :terminal-id (:terminal_id pane)}
    (:tab_id pane) (assoc :tab-id (:tab_id pane))))

(defn- parse-created-handle [output path kind]
  (let [handle (pane-handle (get-in (json/parse-string output true) path))]
    (when-not (every? (comp some? handle) [:workspace-id :pane-id :terminal-id])
      (throw (ex-info (str "Herdr did not return the required " kind " identifiers")
                      {:output output})))
    handle))

(defn parse-created-workspace [output]
  (let [handle (parse-created-handle output [:result :root_pane] "workspace")]
    (when-not (:tab-id handle)
      (throw (ex-info "Herdr did not return the required workspace tab identifier"
                      {:output output})))
    handle))

(defn parse-created-pane [output]
  (parse-created-handle output [:result :pane] "pane"))

(defn- workspaces [session]
  (get-in (parsed (run-scoped! session "workspace" "list"))
          [:result :workspaces]))

(defn stop-role! [session handle]
  (run-scoped! session "pane" "close" (:pane-id handle))
  nil)

(defn- split-placement [handles]
  (case (count handles)
    1 {:target (-> handles first :pane-id) :direction "right"}
    2 {:target (-> handles first :pane-id) :direction "down"}
    3 {:target (-> handles second :pane-id) :direction "down"}
    {:target (-> handles last :pane-id)
     :direction (if (even? (count handles)) "right" "down")}))

(defn create-role! [project-root session role-spec handles]
  (let [label (:role role-spec)
        project-label (str (.getFileName (fs/path project-root)))
        cwd (str (or (:worktree-path role-spec) project-root))]
    (if (empty? handles)
      (do
        (doseq [workspace (filter #(contains? #{project-label "SwarmForge"}
                                              (:label %))
                                  (workspaces session))]
          (run-scoped! session "workspace" "close" (:workspace_id workspace)))
        (let [handle (-> (run-scoped! session "workspace" "create"
                                     "--cwd" cwd "--label" project-label "--no-focus")
                         :out
                         parse-created-workspace)]
          (run-scoped! session "tab" "rename" (:tab-id handle) "SwarmForge")
          (run-scoped! session "pane" "rename" (:pane-id handle) label)
          handle))
      (let [{:keys [target direction]} (split-placement handles)
            handle (-> (run-scoped! session "pane" "split" target
                                    "--direction" direction "--ratio" "0.5"
                                    "--cwd" cwd "--no-focus")
                       :out
                       parse-created-pane)]
        (run-scoped! session "pane" "rename" (:pane-id handle) label)
        handle))))

(defn launch-role! [session handle command]
  (run-scoped! session "pane" "run" (:pane-id handle) command)
  (when-let [role (:role handle)]
    (run-scoped! session "agent" "rename" (:pane-id handle) role))
  nil)

(defn role-alive? [session handle]
  (zero? (:exit (run-scoped session "pane" "get" (:pane-id handle)))))

(defn send-line! [session handle text]
  (run-scoped! session "pane" "run" (:pane-id handle) text)
  nil)

(defn attach-command [{:keys [project-root session]} handle]
  (str "cd " (sq project-root) " && exec herdr --session " (sq session)
       (when handle
         (str " terminal attach " (sq (:terminal-id handle))))))

(defn- runtime-from-state [project-root state]
  {:project-root (fs/absolutize (fs/path project-root))
   :session (:instance state)})

(defn- handles-in-layout-order [roles]
  (->> roles
       (map-indexed (fn [insertion-index [_ {:keys [handle]}]]
                      {:handle handle
                       :insertion-index insertion-index
                       :layout-index (or (:layout-index handle)
                                         Long/MAX_VALUE)}))
       (sort-by (juxt :layout-index :insertion-index))
       (mapv :handle)))

(def adapter
  {:start! (fn [project-root _options]
             (let [session (session-name project-root)]
               (start-session! project-root session)))
   :prepare-role! (fn [project-root state role-spec]
                    (let [role (:role role-spec)
                          existing-handle (get-in state [:roles role :handle])
                          handles (handles-in-layout-order (:roles state))
                          layout-index (or (:layout-index existing-handle)
                                           (count handles))]
                      (let [handle (create-role! project-root (:instance state)
                                                 role-spec handles)]
                        (when existing-handle
                          (stop-role! (:instance state) existing-handle))
                        (assoc handle :layout-index layout-index :role role))))
   :launch-role! (fn [_project-root state handle command]
                   (launch-role! (:instance state) handle command))
   :stop-role! (fn [_project-root state handle]
                 (stop-role! (:instance state) handle))
   :role-alive? (fn [_project-root state handle]
                  (role-alive? (:instance state) handle))
   :send-line! (fn [_project-root state handle text]
                 (send-line! (:instance state) handle text))
   :attach-command (fn [project-root state handle]
                     (attach-command (runtime-from-state project-root state) handle))
   :stop! (fn [_project-root state _handles]
            (stop-session! (:instance state)))
   :presentation-mode (fn [_project-root _state] :integrated)})
