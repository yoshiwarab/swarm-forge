(ns swarm-runtime
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [runtimes.tmux :as tmux]))

(def state-version 1)
(def ^:dynamic *adapters* {:tmux tmux/adapter})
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
             root previous-state (vec (vals (:roles previous-state)))))
        instance ((:start! selected-adapter) root options)]
    (write-state! root {:version state-version
                        :kind kind
                        :instance instance
                        :roles {}})))

(defn start-role! [root role-spec command]
  (let [root (project-root root)
        state (read-state root)
        selected-adapter (adapter state)
        role (:role role-spec)
        handle (atom nil)]
    (try
      (let [prepared ((:prepare-role! selected-adapter) root state role-spec)
            next-state (assoc-in state [:roles role] prepared)]
        (reset! handle prepared)
        (write-state! root next-state)
        ((:launch-role! selected-adapter) root next-state prepared command)
        prepared)
      (catch Exception error
        (when @handle
          (try
            ((:stop-role! selected-adapter) root state @handle)
            (catch Exception _ nil))
          (try
            (write-state! root (update state :roles dissoc role))
            (catch Exception _ nil)))
        (throw error)))))

(defn- role-handle [state role]
  (or (get-in state [:roles role])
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
    ((:stop! (adapter state)) root state (vec (vals (:roles state))))))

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
