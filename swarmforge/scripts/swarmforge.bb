#!/usr/bin/env bb

(load-file (str (.getParent (java.io.File. *file*)) "/handoff_daemon.clj"))
(load-file (str (.getParent (java.io.File. *file*)) "/shared_articles.clj"))
(load-file (str (.getParent (java.io.File. *file*)) "/worktree_bootstrap.clj"))
(load-file (str (.getParent (java.io.File. *file*)) "/runtimes/tmux.clj"))
(load-file (str (.getParent (java.io.File. *file*)) "/runtimes/herdr.clj"))
(load-file (str (.getParent (java.io.File. *file*)) "/swarm_runtime.clj"))

(ns swarmforge
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]
            [handoff-daemon :as handoff-daemon]
            [shared-articles :as shared-articles]
            [swarm-runtime :as runtime]
            [worktree-bootstrap :as worktree-bootstrap]))

(def session-prefix "swarmforge")
(def agent-window "swarm")
(def red "\u001b[0;31m")
(def green "\u001b[0;32m")
(def yellow "\u001b[1;33m")
(def cyan "\u001b[0;36m")
(def bold "\u001b[1m")
(def reset "\u001b[0m")

(defn sh [& args]
  (apply process/sh args))

(defn sh-ok? [& args]
  (zero? (:exit (apply process/sh (concat [{:continue true}] args)))))

(defn sh-out [& args]
  (str/trim (:out (apply process/sh args))))

(defn command-exists? [command]
  (sh-ok? "sh" "-c" (str "command -v " command " >/dev/null 2>&1")))

(defn env-long [name default-value]
  (if-let [value (System/getenv name)]
    (if (re-matches #"[0-9]+" value)
      (Long/parseLong value)
      default-value)
    default-value))

(defn fail! [message]
  (binding [*out* *err*]
    (println message))
  (System/exit 1))

(defn sq [value]
  (str "'" (str/replace (str value) #"'" "'\"'\"'") "'"))

(defn normalize-terminal-backend [backend]
  (case (str/lower-case backend)
    ("iterm" "iterm2" "iterm.app") "iterm2"
    ("terminal" "terminal-app" "terminal.app") "terminal-app"
    ("windows" "windows-terminal" "wt") "windows-terminal"
    ("none" "current" "fallback") "none"
    (str/lower-case backend)))

(defn detect-terminal-backend []
  (if-let [backend (System/getenv "SWARMFORGE_TERMINAL")]
    (normalize-terminal-backend backend)
    (cond
      (command-exists? "osascript") (if (= (System/getenv "TERM_PROGRAM") "iTerm.app")
                                      "iterm2"
                                      "terminal-app")
      (command-exists? "wt.exe") "windows-terminal"
      :else "none")))

(defn display-name-for-role [role]
  (->> (str/split (str/replace role #"[-_]" " ") #"\s+")
       (remove str/blank?)
       (map str/capitalize)
       (str/join " ")))

(defn session-name-for-role [role]
  (str session-prefix "-" role))

(defn worktree-path-for-name [worktrees-dir worktree]
  (fs/path worktrees-dir worktree))

(defn ensure-in-file! [file pattern]
  (fs/create-dirs (fs/parent file))
  (when-not (fs/exists? file)
    (spit (str file) ""))
  (let [lines (set (str/split-lines (slurp (str file))))]
    (when-not (contains? lines pattern)
      (spit (str file) (str pattern "\n") :append true))))

(defn ensure-initial-gitignore! [ctx]
  (let [gitignore (fs/path (:working-dir ctx) ".gitignore")]
    (if-not (fs/exists? gitignore)
      (spit (str gitignore) ".swarmforge/\n.worktrees/\n")
      (do
        (ensure-in-file! gitignore ".swarmforge/")
        (ensure-in-file! gitignore ".worktrees/")))))

(defn ensure-runtime-git-excludes! [ctx]
  (let [exclude-file (fs/path (sh-out "git" "-C" (str (:working-dir ctx)) "rev-parse" "--git-path" "info/exclude"))]
    (fs/create-dirs (fs/parent exclude-file))
    (ensure-in-file! exclude-file ".swarmforge/")
    (ensure-in-file! exclude-file ".worktrees/")))

(defn initialize-git-repo! [ctx]
  (when-not (fs/exists? (fs/path (:working-dir ctx) ".git"))
    (sh "git" "init" (str (:working-dir ctx)))
    (sh "git" "-C" (str (:working-dir ctx)) "branch" "-M" "master")
    (ensure-initial-gitignore! ctx)
    (sh "git" "-C" (str (:working-dir ctx)) "add" ".")
    (sh "git" "-C" (str (:working-dir ctx)) "commit" "-m" "Initial swarmforge repository")))

(defn parse-config [ctx]
  (when-not (fs/exists? (:config-file ctx))
    (fail! (str red "Error:" reset " Config not found at " (:config-file ctx))))
  (when-not (fs/exists? (:constitution-file ctx))
    (fail! (str red "Error:" reset " Constitution prompt not found at " (:constitution-file ctx))))
  (let [roles-dir (:roles-dir ctx)
        worktrees-dir (:worktrees-dir ctx)
        working-dir (:working-dir ctx)]
    (loop [lines (map-indexed vector (str/split-lines (slurp (str (:config-file ctx)))))
           rows []
           roles #{}
           worktrees #{}]
      (if-let [[line-index raw-line] (first lines)]
        (let [line-no (inc line-index)
              line (str/trim raw-line)]
          (if (or (str/blank? line) (str/starts-with? line "#"))
            (recur (next lines) rows roles worktrees)
            (let [fields (str/split line #"\s+")]
              (when (< (count fields) 4)
                (fail! (str red "Error:" reset " Invalid config line " line-no ": " line)))
              (let [[keyword role agent worktree & trailing] fields
                    agent (str/lower-case agent)
                    receive-mode (if (#{"task" "batch"} (first trailing))
                                   (first trailing)
                                   "task")
                    extra-arg-tokens (if (#{"task" "batch"} (first trailing))
                                       (rest trailing)
                                       trailing)
                    extra-args (when (seq extra-arg-tokens)
                                 (str/join " " extra-arg-tokens))]
                (when-not (= "window" keyword)
                  (fail! (str red "Error:" reset " Unknown config directive on line " line-no ": " keyword)))
                (when (str/includes? role "_")
                  (fail! (str red "Error:" reset " Invalid role '" role "' on line " line-no ": role names may not contain underscores")))
                (when (contains? roles role)
                  (fail! (str red "Error:" reset " Duplicate role '" role "' in " (:config-file ctx))))
                (when (and (not (#{"none" "master"} worktree)) (contains? worktrees worktree))
                  (fail! (str red "Error:" reset " Duplicate worktree '" worktree "' in " (:config-file ctx))))
                (when (or (str/includes? worktree "/") (#{"." ".."} worktree))
                  (fail! (str red "Error:" reset " Invalid worktree '" worktree "' for role '" role "'")))
                (when-not (#{"claude" "codex" "copilot" "grok"} agent)
                  (fail! (str red "Error:" reset " Unsupported agent '" agent "' for role '" role "'")))
                (when-not (#{"task" "batch"} receive-mode)
                  (fail! (str red "Error:" reset " Invalid receive mode '" receive-mode "' for role '" role "' on line " line-no ": expected task or batch")))
                (when-not (fs/exists? (fs/path roles-dir (str role ".prompt")))
                  (fail! (str red "Error:" reset " Missing role prompt " (fs/path roles-dir (str role ".prompt")))))
                (let [worktree-path (if (#{"none" "master"} worktree)
                                      working-dir
                                      (worktree-path-for-name worktrees-dir worktree))
                      row {:role role
                           :agent agent
                           :session (session-name-for-role role)
                           :display-name (display-name-for-role role)
                           :worktree-name worktree
                           :worktree-path worktree-path
                           :receive-mode receive-mode
                           :extra-args extra-args}]
                  (recur (next lines)
                         (conj rows row)
                         (conj roles role)
                         (cond-> worktrees (not (#{"none" "master"} worktree)) (conj worktree))))))))
        (do
          (when (empty? rows)
            (fail! (str red "Error:" reset " No windows defined in " (:config-file ctx))))
          (assoc ctx :roles rows))))))

(defn write-sessions-file! [ctx]
  (spit (str (:sessions-file ctx))
        (apply str
               (map-indexed
                (fn [index row]
                  (format "%d\t%s\t%s\t%s\t%s\n"
                          (inc index) (:role row) (:session row) (:display-name row) (:agent row)))
                (:roles ctx)))))

(defn write-roles-file! [ctx]
  (spit (str (:roles-file ctx))
        (apply str
               (for [row (:roles ctx)]
                 (format "%s\t%s\t%s\t%s\t%s\t%s\t%s\n"
                         (:role row)
                         (:worktree-name row)
                         (:worktree-path row)
                         (:session row)
                         (:display-name row)
                         (:agent row)
                         (:receive-mode row))))))

(def required-helpers
  ["handoff_lib.bb" "swarm_handoff.sh" "swarm_handoff.bb"
   "ready_for_next.sh" "ready_for_next.bb"
   "done_with_current.sh" "done_with_current.bb"
   "ready_for_next_task.sh" "ready_for_next_task.bb"
   "done_with_current_task.sh" "done_with_current_task.bb"
   "ready_for_next_batch.sh" "ready_for_next_batch.bb"
   "done_with_current_batch.sh" "done_with_current_batch.bb"
   "handoffd.bb" "stop_handoff_daemon.bb" "stop_handoff_daemon.sh"
   "swarm-runtime.bb"
   "swarm-cleanup.sh" "swarm-window-watchdog.sh" "swarm-window-watchdog.bb"
   "swarm-terminal-adapter.sh" "swarmforge.sh" "swarmforge.bb"])

(def terminal-helpers
  ["terminal-app.sh" "iterm2.sh" "ghostty.sh" "windows-terminal.sh" "none.sh"])

(defn check-helper-scripts! [ctx]
  (doseq [helper required-helpers]
    (let [path (fs/path (:script-dir ctx) helper)]
      (when-not (and (fs/exists? path) (fs/executable? path))
        (fail! (str red "Error:" reset " Required helper script not found or not executable: " path)))))
  (doseq [helper terminal-helpers]
    (let [path (fs/path (:script-dir ctx) "terminal-adapters" helper)]
      (when-not (and (fs/exists? path) (fs/executable? path))
        (fail! (str red "Error:" reset " Required terminal adapter not found or not executable: " path))))))

(defn prepare-workspace! [ctx]
  (doseq [dir [(:state-dir ctx) (:notify-dir ctx) (:prompts-dir ctx)
               (:worktrees-dir ctx) (:daemon-dir ctx)]]
    (fs/create-dirs dir))
  (shared-articles/install-missing!
   (:shared-articles-dir ctx)
   (fs/path (:swarm-forge-dir ctx) "constitution" "articles"))
  (check-helper-scripts! ctx)
  (write-sessions-file! ctx)
  (write-roles-file! ctx))

(defn prepare-worktrees! [ctx]
  (doseq [row (:roles ctx)
          :let [worktree-name (:worktree-name row)
                worktree-path (:worktree-path row)
                branch-name (str "swarmforge-" worktree-name)]
          :when (not (#{"none" "master"} worktree-name))]
    (when-not (or (fs/exists? (fs/path worktree-path ".git"))
                  (fs/directory? (fs/path worktree-path ".git")))
      (sh "git" "-C" (str (:working-dir ctx)) "worktree" "add" "--force" "-B" branch-name (str worktree-path) "HEAD"))))

(defn prepare-handoff-dirs! [ctx]
  (doseq [row (:roles ctx)
          dir ["outbox/tmp" "sent" "failed" "inbox/new" "inbox/in_process" "inbox/completed"]]
    (fs/create-dirs (fs/path (:worktree-path row) ".swarmforge" "handoffs" dir))))

(defn sync-worktree-scripts! [ctx]
  (doseq [row (:roles ctx)
          :let [worktree-path (:worktree-path row)]
          :when (not= (str worktree-path) (str (:working-dir ctx)))]
    (let [role-scripts-dir (fs/path worktree-path "swarmforge" "scripts")
          role-state-dir (fs/path worktree-path ".swarmforge")]
      (fs/create-dirs role-scripts-dir)
      (doseq [entry (fs/list-dir (:script-dir ctx))]
        (let [target (fs/path role-scripts-dir (fs/file-name entry))]
          (if (fs/directory? entry)
            (fs/copy-tree entry target {:replace-existing true})
            (fs/copy entry target {:replace-existing true}))))
      (fs/create-dirs (fs/path role-state-dir "notify"))
      (fs/copy (:sessions-file ctx) (fs/path role-state-dir "sessions.tsv") {:replace-existing true})
      (fs/copy (:roles-file ctx) (fs/path role-state-dir "roles.tsv") {:replace-existing true}))))

(defn check-dependency! [command]
  (when-not (command-exists? command)
    (fail! (str red "Error:" reset " '" command "' is required but not installed."))))

(defn check-backend-dependencies! [ctx]
  (doseq [agent (map :agent (:roles ctx))]
    (check-dependency! agent)))

(defn write-agent-instruction-file! [role prompt-file]
  (spit (str prompt-file)
        (str "Read swarmforge/constitution.prompt, then read every file it refers to recursively, and obey all of those instructions.\n"
             "Read swarmforge/roles/" role ".prompt, then read every file it refers to recursively, and follow all of those instructions.\n")))

(defn extra-args-prefix [row]
  (let [args (:extra-args row)]
    (if (str/blank? args) "" (str args " "))))

(defn grok-wants-auto-approve? [row]
  (when-let [args (:extra-args row)]
    (or (str/includes? args "--always-approve")
        (str/includes? args "--yolo")
        (re-find #"--permission-mode\s+bypassPermissions" args))))

(defn grok-permission-prefix [row]
  ;; acceptEdits only auto-approves file edits; bypassPermissions is the
  ;; CLI-enforced mode that matches --always-approve / --yolo.
  (if (grok-wants-auto-approve? row)
    "--permission-mode bypassPermissions "
    "--permission-mode acceptEdits "))

(defn toml-string [value]
  (str "\""
       (str/escape (str value)
                   {\\ "\\\\" \" "\\\"" \newline "\\n" \return "\\r"
                    \tab "\\t" \backspace "\\b" \formfeed "\\f"})
       "\""))

(defn codex-environment-args [role role-script-dir]
  (let [tool-path (str role-script-dir ":" (System/getenv "PATH"))]
    (str "--config " (sq (str "shell_environment_policy.set.PATH="
                               (toml-string tool-path))) " "
         "--config " (sq (str "shell_environment_policy.set.SWARMFORGE_ROLE="
                               (toml-string role))) " ")))

(defn launch-command [ctx index row]
  (let [role (:role row)
        agent (:agent row)
        display (:display-name row)
        role-worktree (:worktree-path row)
        role-script-dir (if (= (str role-worktree) (str (:working-dir ctx)))
                          (:script-dir ctx)
                          (fs/path role-worktree "swarmforge" "scripts"))
        prompt-file (fs/path (:prompts-dir ctx) (str role ".md"))
        base (str "export SWARMFORGE_ROLE=" (sq role)
                  " && export PATH=" (sq (str role-script-dir)) ":$PATH"
                  " && cd " (sq (str role-worktree))
                  " && ")]
    (write-agent-instruction-file! role prompt-file)
    (cond-> (str base
                (case agent
                  "claude" (str "claude --append-system-prompt-file " (sq (str prompt-file)) " --permission-mode acceptEdits -n " (sq (str "SwarmForge " display)) " " (extra-args-prefix row) "\"$(cat " (sq (str prompt-file)) ")\"")
                  "codex" (str "codex -C " (sq (str role-worktree)) " "
                               (codex-environment-args role role-script-dir)
                               (extra-args-prefix row) "\"$(cat "
                               (sq (str prompt-file)) ")\"")
                  "copilot" (str "copilot -C " (sq (str role-worktree)) " --name " (sq (str "SwarmForge " display)) " " (extra-args-prefix row) "-i \"$(cat " (sq (str prompt-file)) ")\"")
                  "grok" (str "grok --cwd " (sq (str role-worktree)) " " (grok-permission-prefix row) (extra-args-prefix row) "--rules \"$(cat " (sq (str prompt-file)) ")\" --verbatim \"$(cat " (sq (str prompt-file)) ")\"")))
      (and (= index 0)
           (= :per-role
              (or (:presentation-mode ctx)
                  (runtime/presentation-mode (:working-dir ctx)))))
      (str "; exit_code=$?; SWARMFORGE_TERMINAL_BACKEND=" (sq (:terminal-backend ctx))
           " nohup " (sq (str (fs/path (:script-dir ctx) "swarm-cleanup.sh")))
           " " (sq (str (:working-dir ctx)))
           " " (sq (str (:window-ids-file ctx)))
           " >/dev/null 2>&1 & exit $exit_code"))))

(defn launch-role! [ctx index row]
  (let [session (:session row)
        display (:display-name row)
        prompt-file (fs/path (:prompts-dir ctx) (str (:role row) ".md"))
        command (launch-command ctx index row)]
    (runtime/start-role! (:working-dir ctx) row command)
    (println (str "  " cyan "[" display "]" reset " started in session " session))))

(defn stop-handoff-daemon! [ctx]
  (process/sh {:continue true}
              "bb" (str (fs/path (:script-dir ctx) "stop_handoff_daemon.bb"))
              (str (:working-dir ctx))))

(defn role-launch-order [roles]
  (let [indexed (vec (map-indexed vector roles))]
    (if (> (count indexed) 1)
      (conj (vec (rest indexed)) (first indexed))
      indexed)))

(defn launch-roles! [ctx]
  (let [delay-ms (env-long "SWARMFORGE_AGENT_START_DELAY_MS" 1500)]
    (try
      (doseq [[launch-index [config-index row]] (map-indexed vector (role-launch-order (:roles ctx)))]
        (when (pos? launch-index)
          (Thread/sleep delay-ms))
        (launch-role! ctx config-index row))
      (catch Exception error
        (runtime/stop! (:working-dir ctx))
        (stop-handoff-daemon! ctx)
        (throw error)))))

(defn uname []
  (str/trim (:out (process/sh {:continue true} "uname" "-s"))))

(defn linux-systemd-running? []
  (let [result (process/sh {:continue true} "systemctl" "is-system-running")
        state (str/trim (:out result))]
    (#{"running" "degraded"} state)))

(defn sleep-inhibitor-prefix []
  (when-not (= "0" (System/getenv "SWARMFORGE_PREVENT_SLEEP"))
    (case (uname)
      "Darwin" (when (command-exists? "caffeinate")
                 ["caffeinate" "-dims"])
      "Linux" (when (and (command-exists? "systemd-inhibit")
                         (command-exists? "systemctl")
                         (linux-systemd-running?))
                ["systemd-inhibit"
                 "--what=sleep:idle"
                 "--who=SwarmForge"
                 "--why=SwarmForge swarm is active"])
      nil)))

(defn start-handoff-daemon! [ctx]
  (let [stop-file (fs/path (:daemon-dir ctx) "stop")
        pid-file (fs/path (:daemon-dir ctx) "handoffd.pid")
        direct-command [(str (fs/path (:script-dir ctx) "handoffd.bb"))
                        (str (:working-dir ctx))]
        inhibitor (vec (sleep-inhibitor-prefix))]
    (fs/delete-if-exists stop-file)
    (fs/delete-if-exists pid-file)
    (let [{:keys [sleep-prevention?]}
          (handoff-daemon/start!
           (merge
            (handoff-daemon/production-options
             {:pid-file pid-file
              :log-file (:handoff-daemon-log ctx)
              :warn! (fn [message]
                       (binding [*out* *err*]
                         (println (str yellow "Warning:" reset " " message)))
                       (spit (str (:handoff-daemon-log ctx))
                             (str message "\n")
                             :append true))})
            {:inhibited-command (when (seq inhibitor)
                                  (into inhibitor direct-command))
             :direct-command direct-command}))]
      (println (str green "Started handoff daemon"
                    (when sleep-prevention? " with OS sleep prevention")
                    "."
                    reset)))))

(defn adapter-script [ctx command & args]
  (let [script (str "SCRIPT_DIR=" (sq (str (:script-dir ctx))) "\n"
                    "WORKING_DIR=" (sq (str (:working-dir ctx))) "\n"
                    "source " (sq (str (fs/path (:script-dir ctx) "swarm-terminal-adapter.sh")))
                    " && load_terminal_backend " (sq (:terminal-backend ctx))
                    " && " command
                    (apply str (map #(str " " (sq %)) args)))]
    ["zsh" "-c" script]))

(defn terminal-call [ctx command & args]
  (apply process/sh (apply adapter-script ctx command args)))

(defn terminal-call-ok? [ctx command & args]
  (zero? (:exit (apply process/sh (concat [{:continue true}] (apply adapter-script ctx command args))))))

(defn terminal-call-out [ctx command & args]
  (str/trim (:out (apply terminal-call ctx command args))))

(defn attachment-enabled? []
  (not= "0" (System/getenv "SWARMFORGE_ATTACH")))

(defn open-terminal-surfaces! [ctx]
  (if (terminal-call-ok? ctx "terminal_backend_can_open_sessions")
    (do
      (println (str "Opening separate " (terminal-call-out ctx "terminal_backend_label") " surfaces for each session..."))
      (when (terminal-call-ok? ctx "terminal_backend_tracks_windows")
        (spit (str (:window-ids-file ctx)) "")
        (spit (str (:window-state-file ctx)) ""))
      (let [{:keys [rows watchdog?]} (runtime/presentation-plan (:working-dir ctx) (:roles ctx))
            presentation-rows rows]
       (loop [rows presentation-rows
             index 0
             previous-window-id ""]
        (when-let [row (first rows)]
          (let [window-id (terminal-call-out ctx "terminal_open_session"
                                             (:session row)
                                             (str "SwarmForge " (:display-name row))
                                             previous-window-id
                                             (runtime/attach-command (:working-dir ctx) (:role row)))]
            (if (terminal-call-ok? ctx "terminal_backend_tracks_windows")
              (do
                (spit (str (:window-ids-file ctx)) (str window-id "\n") :append true)
                (spit (str (:window-state-file ctx))
                      (format "%d\t%s\t%s\t%s\t%s\n" (inc index) window-id (:session row) (str "SwarmForge " (:display-name row)) (or (:role row) ""))
                      :append true)
                (recur (next rows) (inc index) window-id))
              (recur (next rows) (inc index) previous-window-id)))))
      (if (and watchdog? (terminal-call-ok? ctx "terminal_backend_tracks_windows"))
        (process/process [(str (fs/path (:script-dir ctx) "swarm-window-watchdog.sh"))
                          (str (:window-state-file ctx))
                          (str (:window-ids-file ctx))
                          "1"
                          (str (:working-dir ctx))
                          (:terminal-backend ctx)]
                         {:out (str (:window-watchdog-log ctx))
                          :err :out})
        (println (str yellow (terminal-call-out ctx "terminal_backend_label") " surfaces are not trackable or use an integrated runtime; window watchdog is disabled." reset)))))
    (do
      (println (str yellow "No terminal backend found; attaching current shell to '" (-> ctx :roles first :session) "' instead." reset))
      (process/sh {:in :inherit :out :inherit :err :inherit}
                  "zsh" "-lc"
                  (runtime/attach-command
                   (:working-dir ctx)
                   (when (= :per-role (runtime/presentation-mode (:working-dir ctx)))
                     (-> ctx :roles first :role)))))))

(defn present-runtime! [ctx]
  (if (attachment-enabled?)
    (open-terminal-surfaces! ctx)
    (println (str yellow
                  "Terminal attachment disabled by SWARMFORGE_ATTACH=0; "
                  "the runtime and agents remain active."
                  reset))))

(defn context [working-dir]
  (let [working-dir (fs/absolutize (fs/path working-dir))
        script-dir (fs/parent *file*)
        swarm-forge-dir (fs/path working-dir "swarmforge")
        state-dir (fs/path working-dir ".swarmforge")
        daemon-dir (fs/path state-dir "daemon")]
    {:working-dir working-dir
     :script-dir script-dir
     :shared-articles-dir (fs/path script-dir "shared-articles")
     :swarm-forge-dir swarm-forge-dir
     :worktrees-dir (fs/path working-dir ".worktrees")
     :config-file (fs/path swarm-forge-dir "swarmforge.conf")
     :roles-dir (fs/path swarm-forge-dir "roles")
     :constitution-file (fs/path swarm-forge-dir "constitution.prompt")
     :state-dir state-dir
     :notify-dir (fs/path state-dir "notify")
     :window-ids-file (fs/path state-dir "window-ids")
     :window-state-file (fs/path state-dir "windows.tsv")
     :window-watchdog-log (fs/path state-dir "window-watchdog.log")
     :sessions-file (fs/path state-dir "sessions.tsv")
     :roles-file (fs/path state-dir "roles.tsv")
     :prompts-dir (fs/path state-dir "prompts")
     :daemon-dir daemon-dir
     :handoff-daemon-log (fs/path daemon-dir "handoffd.log")
     :runtime-file (fs/path state-dir "runtime.edn")}))

(defn prepare-ctx [ctx]
  (-> ctx
      parse-config
      (assoc :terminal-backend (detect-terminal-backend))))

(defn test-parse! [root]
  (let [ctx (prepare-ctx (context root))]
    (runtime/selected-kind {})
    (prepare-workspace! ctx)
    (doseq [row (:roles ctx)]
      (println (str (:role row) " " (:display-name row) " " (:worktree-path row) " "
                    (:receive-mode row)
                    (when-let [extra (:extra-args row)] (str " " extra)))))
    (print (slurp (str (:roles-file ctx))))
    (print (slurp (str (:sessions-file ctx))))))

(defn run-main! [root]
  (check-dependency! "git")
  (check-dependency! "bb")
  (let [ctx (context root)]
    (initialize-git-repo! ctx)
    (ensure-runtime-git-excludes! ctx)
    (let [ctx (prepare-ctx ctx)]
      (check-backend-dependencies! ctx)
      (prepare-workspace! ctx)
      (prepare-worktrees! ctx)
      (shared-articles/install-for-role-worktrees!
       (:shared-articles-dir ctx) (:roles ctx))
      (worktree-bootstrap/run! (:working-dir ctx) (:roles ctx))
      (runtime/start! (:working-dir ctx) {})
      (prepare-handoff-dirs! ctx)
      (let [ctx (assoc ctx :terminal-backend (detect-terminal-backend))]
        (stop-handoff-daemon! ctx)
        (println (str cyan bold))
        (println "  SwarmForge v1.0 Starting")
        (println "  Disciplined agents build better software")
        (println reset)
        (println (str green "Launching SwarmForge runtime roles..." reset))
        (sync-worktree-scripts! ctx)
        (start-handoff-daemon! ctx)
        (println (str green "Starting agents..." reset))
        (launch-roles! ctx)
        (println)
        (println (str green bold "SwarmForge is ready." reset))
        (println "Working directory:" (str (:working-dir ctx)))
        (println "Sessions:")
        (doseq [row (:roles ctx)]
          (println (str "  " (:display-name row) ": " (:session row))))
        (println)
        (println (str green "Tip: Write a handoff draft and run swarm_handoff.sh while the swarm is running." reset))
        (println (str green "Tip: Reattach manually with: "
                      (runtime/attach-command (:working-dir ctx) (-> ctx :roles first :role))
                      reset))
        (println)
        (present-runtime! ctx)))))

(defn test-terminal-bridge! [root backend]
  (let [local-script-dir (fs/path root "swarmforge" "scripts")
        ctx (cond-> (assoc (context root) :terminal-backend backend)
              (fs/exists? local-script-dir) (assoc :script-dir local-script-dir))]
    (println (terminal-call-out ctx
                                "terminal_open_session"
                                "swarmforge-specifier"
                                "SwarmForge Specifier"
                                ""
                                (runtimes.tmux/attach-command
                                 (runtimes.tmux/runtime (:working-dir ctx))
                                 "swarmforge-specifier")))))

(defn test-tmux-base-indexes! [tmux-socket]
  (let [tmux-runtime {:socket tmux-socket
                      :socket-dir (str (fs/parent (fs/path tmux-socket)))
                      :window-base-index 0
                      :pane-base-index 0}
        detected (runtimes.tmux/detect-base-indexes tmux-runtime)]
    (println (:window-base-index detected) (:pane-base-index detected))))

(defn test-launch-command! [root agent & [extra-args]]
  (let [ctx (assoc (context root)
                   :terminal-backend "none"
                   :presentation-mode :per-role)
        row {:role "coder"
             :agent agent
             :session "swarmforge-coder"
             :display-name "Coder"
             :worktree-name "master"
             :worktree-path (fs/path root)
             :receive-mode "task"
             :extra-args extra-args}]
    (fs/create-dirs (:prompts-dir ctx))
    (println (launch-command ctx 0 row))))

(defn test-sleep-inhibitor-prefix! []
  (println (str/join " " (or (sleep-inhibitor-prefix) []))))

(defn test-attach-policy! []
  (with-redefs [open-terminal-surfaces! (fn [_] (println "opened"))]
    (present-runtime! {})))

(defn test-role-launch-order! [& roles]
  (doseq [[index role] (role-launch-order roles)]
    (println index role)))

(defn -main [& args]
  (case (first args)
    "--test-parse" (test-parse! (or (second args) (System/getProperty "user.dir")))
    "--test-terminal-bridge" (test-terminal-bridge! (or (second args) (System/getProperty "user.dir")) (nth args 2))
    "--test-tmux-base-indexes" (test-tmux-base-indexes! (second args))
    "--test-launch-command" (apply test-launch-command!
                                     (or (second args) (System/getProperty "user.dir"))
                                     (drop 2 args))
    "--test-agent-start-delay" (println (env-long "SWARMFORGE_AGENT_START_DELAY_MS" 1500))
    "--test-role-launch-order" (apply test-role-launch-order! (rest args))
    "--test-attach-policy" (test-attach-policy!)
    "--test-sleep-inhibitor-prefix" (test-sleep-inhibitor-prefix!)
    (run-main! (or (first args) (System/getProperty "user.dir")))))

(apply -main *command-line-args*)
