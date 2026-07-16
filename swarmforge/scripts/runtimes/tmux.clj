(ns runtimes.tmux
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]))

(def ^:dynamic *run-process* process/sh)
(def ^:dynamic *sleep* #(Thread/sleep %))

(defn- run
  [options & args]
  (apply *run-process* (concat [options] args)))

(defn- run!
  [& args]
  (apply *run-process* args))

(defn- sq [value]
  (str "'" (str/replace (str value) #"'" "'\"'\"'") "'"))

(defn runtime [project-root]
  (let [project-root (fs/absolutize (fs/path project-root))
        crc (java.util.zip.CRC32.)
        _ (.update crc (.getBytes (str project-root) java.nio.charset.StandardCharsets/UTF_8))
        socket-dir (fs/path "/tmp" (str "swarmforge-" (or (System/getenv "UID")
                                                            (System/getProperty "user.name"))))]
    {:project-root project-root
     :socket-dir socket-dir
     :socket (str (fs/path socket-dir (str (.getValue crc) ".sock")))
     :window-base-index 0
     :pane-base-index 0}))

(defn agent-target [{:keys [pane-base-index]} session window]
  (str session ":" window "." pane-base-index))

(defn- option [{:keys [socket]} option-name scope default-value]
  (let [scope-args (case scope
                     :session ["show-options" "-gqv"]
                     :window ["show-options" "-gwqv"])
        result (apply run (concat [{:continue true} "tmux" "-S" socket]
                                  scope-args
                                  [option-name]))
        value (str/trim (:out result))]
    (if (re-matches #"[0-9]+" value)
      (Long/parseLong value)
      default-value)))

(defn detect-base-indexes [runtime]
  (fs/create-dirs (:socket-dir runtime))
  (let [socket (:socket runtime)
        probe-session (when-not (zero? (:exit (run {:continue true} "tmux" "-S" socket "info")))
                        (let [session (str "swarmforge-probe-" (.pid (java.lang.ProcessHandle/current)))]
                          (run! "tmux" "-S" socket "new-session" "-d" "-s" session "sleep 60")
                          session))
        window-base-index (option runtime "base-index" :session 0)
        pane-base-index (option runtime "pane-base-index" :window 0)]
    (when probe-session
      (run {:continue true} "tmux" "-S" socket "kill-session" "-t" probe-session))
    (assoc runtime
           :window-base-index window-base-index
           :pane-base-index pane-base-index)))

(defn role-alive? [{:keys [socket]} session]
  (zero? (:exit (run {:continue true} "tmux" "-S" socket "has-session" "-t" session))))

(defn create-role! [{:keys [socket]} session title window]
  (run! "tmux" "-S" socket "new-session" "-d" "-s" session "-n" window)
  (run! "tmux" "-S" socket "rename-window" "-t" (str session ":" window) title)
  (run! "tmux" "-S" socket "set-window-option" "-t" (str session ":" title) "allow-rename" "off"))

(defn send-command! [{:keys [socket] :as runtime} session window command]
  (run! "tmux" "-S" socket "send-keys" "-t"
        (agent-target runtime session window) command "Enter"))

(defn send-line! [{:keys [socket]} session text]
  (let [send-text (run! "tmux" "-S" socket "send-keys" "-t" session "-l" text)
        _ (*sleep* 150)
        send-carriage-return (run! "tmux" "-S" socket "send-keys" "-t" session "C-m")
        _ (*sleep* 50)
        send-line-feed (run! "tmux" "-S" socket "send-keys" "-t" session "C-j")]
    (doseq [[message result] [["tmux send text failed" send-text]
                              ["tmux send carriage return failed" send-carriage-return]
                              ["tmux send line feed failed" send-line-feed]]]
      (when-not (zero? (:exit result))
        (throw (ex-info message result))))))

(defn stop-role! [{:keys [socket]} session]
  (run {:continue true} "tmux" "-S" socket "kill-session" "-t" session))

(defn list-roles [{:keys [socket]}]
  (let [result (run {:continue true} "tmux" "-S" socket
                    "list-sessions" "-F" "#{session_name}")]
    (if (zero? (:exit result))
      (->> (str/split-lines (:out result)) (remove str/blank?) vec)
      [])))

(defn attach-command [{:keys [project-root socket]} session]
  (str "cd " (sq project-root)
       " && exec tmux -S " (sq socket)
       " attach-session -t " (sq session)))

(defn environment [{:keys [socket]}]
  (str/trim (:out (run! "tmux" "-S" socket "display-message" "-p"
                        "#{socket_path},#{pid},#{pane_id}"))))

(defn attach! [{:keys [socket]} session]
  (run! {:in :inherit :out :inherit :err :inherit}
        "tmux" "-S" socket "attach-session" "-t" session))
