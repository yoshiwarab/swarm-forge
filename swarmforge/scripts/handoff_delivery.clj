(ns handoff-delivery
  (:require [babashka.fs :as fs]
            [clojure.string :as str]))

(defn permanent-error [message data]
  (ex-info message (assoc data :handoff/error :permanent)))

(defn notification-error [message data cause]
  (ex-info message (assoc data :handoff/error :notification) cause))

(defn retryable-notification? [error]
  (= :notification (:handoff/error (ex-data error))))

(defn parse-message [path]
  (let [content (slurp (str path))
        [header body] (str/split content #"\n\n" 2)
        headers (into {}
                      (for [line (str/split-lines header)
                            :let [[k v] (str/split line #": " 2)]
                            :when (and k v)]
                        [k v]))]
    {:headers headers :body (or body "")}))

(defn render-message [headers body]
  (let [preferred ["id" "from" "to" "recipient" "priority" "type" "role" "commit"
                   "message" "created_at" "enqueued_at" "dequeued_at" "completed_at"]
        remaining (->> (keys headers) (remove (set preferred)) sort)]
    (str (str/join "\n"
                   (for [k (concat preferred remaining)
                         :let [v (get headers k)]
                         :when v]
                     (str k ": " v)))
         "\n\n" body)))

(defn target-path [role-info filename]
  (fs/path (:worktree-path role-info)
           ".swarmforge" "handoffs" "inbox" "new" filename))

(defn- write-once! [target content]
  (when-not (fs/exists? target)
    (let [temporary (fs/path (fs/parent target)
                             (str "." (fs/file-name target) "."
                                  (java.util.UUID/randomUUID) ".tmp"))]
      (try
        (spit (str temporary) content)
        (try
          (fs/move temporary target {:replace-existing false})
          (catch java.nio.file.FileAlreadyExistsException _ nil))
        (finally
          (fs/delete-if-exists temporary))))))

(defn deliver!
  "Creates each recipient inbox item before notification. The sender's outbox
  item remains in place until every notification succeeds, so notification
  failures are retryable. Fixed target names and write-once renames make those
  retries idempotent."
  [{:keys [roles sender-role path now notify! move-sent!]}]
  (let [filename (fs/file-name path)
        message (parse-message path)
        recipients (some->> (get-in message [:headers "to"])
                            (#(str/split % #","))
                            (map str/trim)
                            (remove str/blank?)
                            seq)
        recipients (or recipients
                       (throw (permanent-error "missing to header" {:path path})))
        resolved (mapv (fn [recipient]
                         [recipient
                          (or (get roles recipient)
                              (throw (permanent-error
                                      (str "unknown recipient " recipient)
                                      {:recipient recipient})))])
                       recipients)]
    (doseq [[recipient role-info] resolved]
      (let [target (target-path role-info filename)]
        (fs/create-dirs (fs/parent target))
        (write-once!
         target
         (render-message
          (assoc (:headers message)
                 "recipient" recipient
                 "enqueued_at" (now))
          (:body message)))
        (try
          (notify! recipient)
          (catch Exception error
            (throw (notification-error
                    (str "notification failed for " recipient)
                    {:recipient recipient :target target}
                    error))))))
    (move-sent! sender-role path)))

(defn process!
  "Processes one outbox item and classifies failures. Notification failures
  remain retryable; all other failures use the daemon's failed-item archive."
  [{:keys [deliver-options fail! log!]}]
  (let [path (:path deliver-options)]
    (try
      (deliver! deliver-options)
      :delivered
      (catch Exception error
        (log! "error" (str path) (.getMessage error))
        (if (retryable-notification? error)
          (do
            (log! "notification-retry-pending" (str path) (.getMessage error))
            :retry-pending)
          (do
            (try
              (fail! path (.getMessage error))
              (catch Exception nested
                (log! "failed-to-archive" (str path) (.getMessage nested))))
            :failed))))))
