(ns swarm-runtime
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [runtimes.herdr :as herdr]
            [runtimes.tmux :as tmux]))

(def state-version 1)
(def ^:dynamic *adapters* {:tmux tmux/adapter :herdr herdr/adapter})
(def ^:dynamic *getenv* #(System/getenv %))

(defn- project-root [root]
  (fs/absolutize (fs/path root)))

(defn- state-file [root]
  (fs/path (project-root root) ".swarmforge" "runtime.edn"))

(defn selected-kind [options]
  (let [raw (or (:kind options) (*getenv* "SWARMFORGE_RUNTIME") "tmux")
        kind (keyword (str/lower-case (name raw)))]
    (when-not (contains? *adapters* kind)
      (throw (ex-info (str "Unsupported SwarmForge runtime '" (name kind)
                           "'. Supported runtimes: "
                           (str/join ", " (sort (map name (keys *adapters*)))))
                      {:kind kind :supported (set (keys *adapters*))})))
    kind))

(defn write-state! [root state]
  (let [path (state-file root)
        parent (fs/parent path)]
    (fs/create-dirs parent)
    (let [temp (fs/create-temp-file {:dir parent :prefix "runtime." :suffix ".tmp"})]
      (spit (str temp) (str (pr-str state) "\n"))
      (java.nio.file.Files/move temp path
                                (into-array java.nio.file.CopyOption
                                            [java.nio.file.StandardCopyOption/ATOMIC_MOVE
                                             java.nio.file.StandardCopyOption/REPLACE_EXISTING])))
    state))

(defn read-state [root]
  (let [path (state-file root)]
    (when-not (fs/exists? path)
      (throw (ex-info (str "No SwarmForge runtime state at " path) {:path path})))
    (let [state (edn/read-string (slurp (str path)))]
      (when-not (= state-version (:version state))
        (throw (ex-info (str "Unsupported runtime state version " (:version state)
                             "; expected " state-version)
                        {:version (:version state) :expected state-version})))
      state)))

(defn- adapter [state]
  (or (get *adapters* (:kind state))
      (throw (ex-info (str "Runtime adapter unavailable for " (name (:kind state)))
                      {:kind (:kind state)}))))

(defn start! [root options]
  (let [root (project-root root)
        kind (selected-kind options)
        selected-adapter (get *adapters* kind)
        path (state-file root)
        previous-state (when (fs/exists? path) (read-state root))
        _ (when previous-state
            ((:stop! (adapter previous-state))
             root previous-state (mapv :handle (vals (:roles previous-state)))))
        _ (fs/delete-if-exists path)]
    (try
      (let [instance ((:start! selected-adapter) root options)
            next-state {:version state-version
                        :kind kind
                        :instance instance
                        :roles {}}]
        (try
          (write-state! root next-state)
          (catch Exception error
            (try
              ((:stop! selected-adapter) root next-state [])
              (catch Exception _ nil))
            (fs/delete-if-exists path)
            (throw error))))
      (catch Exception error
        (fs/delete-if-exists path)
        (throw error)))))

(defn start-role! [root role-spec command]
  (let [root (project-root root)
        state (read-state root)
        selected-adapter (adapter state)
        role (:role role-spec)
        handle (atom nil)]
    (try
      (let [prepared ((:prepare-role! selected-adapter) root state role-spec)
            starting-state (assoc-in state [:roles role]
                                     {:status :starting :handle prepared})]
        (reset! handle prepared)
        (write-state! root starting-state)
        ((:launch-role! selected-adapter) root starting-state prepared command)
        (write-state! root (assoc-in starting-state [:roles role :status] :ready))
        prepared)
      (catch Exception error
        (when @handle
          (if-let [cleanup-error (try
                                   ((:stop-role! selected-adapter) root state @handle)
                                   nil
                                   (catch Exception cleanup-error cleanup-error))]
            (do
              (write-state! root
                            (assoc-in state [:roles role]
                                      {:status :cleanup-failed :handle @handle}))
              (throw (ex-info (.getMessage error)
                              (assoc (ex-data error) :cleanup-error cleanup-error)
                              error)))
            (write-state! root (update state :roles dissoc role))))
        (throw error)))))

(defn- role-handle [state role]
  (or (get-in state [:roles role :handle])
      (throw (ex-info (str "Unknown runtime role '" role "'") {:role role}))))

(defn role-alive? [root role]
  (let [root (project-root root)
        state (read-state root)]
    ((:role-alive? (adapter state)) root state (role-handle state role))))

(defn send-line! [root role text]
  (let [root (project-root root)
        state (read-state root)]
    ((:send-line! (adapter state)) root state (role-handle state role) text)))

(defn attach-command [root role]
  (let [root (project-root root)
        state (read-state root)
        handle (when role (role-handle state role))]
    ((:attach-command (adapter state)) root state handle)))

(defn stop! [root]
  (let [root (project-root root)
        state (read-state root)]
    ((:stop! (adapter state)) root state (mapv :handle (vals (:roles state))))
    (fs/delete-if-exists (state-file root))
    nil))

(defn roles-ready? [root roles]
  (let [state (read-state root)]
    (every? #(= :ready (get-in state [:roles % :status])) roles)))

(defn presentation-mode [root]
  (let [root (project-root root)
        state (read-state root)]
    ((:presentation-mode (adapter state)) root state)))

(defn presentation-plan [root roles]
  (let [mode (presentation-mode root)]
    {:mode mode
     :rows (if (= :integrated mode)
             [{:role nil :session "" :display-name "Runtime"}]
             roles)
     :watchdog? (= :per-role mode)}))
