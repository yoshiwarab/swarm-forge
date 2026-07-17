(ns swarmforge.runtime-herdr-test
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [runtimes.herdr :as herdr]
            [swarm-runtime :as runtime]))

(def created-json
  "{\"result\":{\"root_pane\":{\"pane_id\":\"w1:p1\",\"tab_id\":\"w1:t1\",\"terminal_id\":\"term_1\",\"workspace_id\":\"w1\"},\"workspace\":{\"label\":\"project\",\"workspace_id\":\"w1\"}}}")

(def split-json
  "{\"result\":{\"pane\":{\"pane_id\":\"w1:p2\",\"terminal_id\":\"term_2\",\"workspace_id\":\"w1\"}}}")

(def replacement-json
  "{\"result\":{\"pane\":{\"pane_id\":\"w1:p3\",\"terminal_id\":\"term_3\",\"workspace_id\":\"w1\"}}}")

(def fourth-pane-json
  "{\"result\":{\"pane\":{\"pane_id\":\"w1:p4\",\"terminal_id\":\"term_4\",\"workspace_id\":\"w1\"}}}")

(deftest herdr-runtime-places-roles-in-one-project-workspace
  (let [commands (atom [])
        run! (fn [& args]
               (swap! commands conj (vec args))
               (cond
                 (= ["workspace" "list"] (take-last 2 args))
                 {:exit 0 :out "{\"result\":{\"workspaces\":[{\"workspace_id\":\"w0\",\"label\":\"SwarmForge\"}]}}" :err ""}

                 (some #{"create"} args)
                 {:exit 0 :out created-json :err ""}

                 (some #{"split"} args)
                 {:exit 0 :out split-json :err ""}

                 :else {:exit 0 :out "{}" :err ""}))]
    (binding [herdr/*run-process* run!]
      (let [coder (herdr/create-role! "/tmp/project" "swarmforge-1"
                                      {:role "coder" :worktree-path "/tmp/coder"} [])
            reviewer (herdr/create-role! "/tmp/project" "swarmforge-1"
                                         {:role "reviewer" :worktree-path "/tmp/reviewer"}
                                         [coder])]
        (is (= "w1" (:workspace-id coder) (:workspace-id reviewer)))
        (is (= "w1:p1" (:pane-id coder)))
        (is (= "w1:p2" (:pane-id reviewer)))
        (herdr/stop-role! "swarmforge-1" reviewer)))
    (let [commands (mapv #(if (map? (first %)) (subvec % 1) %) @commands)]
      (is (some #{["herdr" "--session" "swarmforge-1"
                   "workspace" "close" "w0"]}
                commands))
      (is (some #{["herdr" "--session" "swarmforge-1"
                   "workspace" "create" "--cwd" "/tmp/coder"
                   "--label" "project" "--no-focus"]}
                commands))
      (is (some #{["herdr" "--session" "swarmforge-1"
                   "tab" "rename" "w1:t1" "SwarmForge"]}
                commands))
      (is (some #{["herdr" "--session" "swarmforge-1"
                   "pane" "split" "w1:p1" "--direction" "right"
                   "--ratio" "0.5" "--cwd" "/tmp/reviewer" "--no-focus"]}
                commands))
      (is (some #{["herdr" "--session" "swarmforge-1"
                   "pane" "close" "w1:p2"]}
                commands)))))

(deftest restarting-one-herdr-role-replaces-only-that-pane
  (let [commands (atom [])
        state {:instance "swarmforge-1"
               :roles {"coder" {:handle {:workspace-id "w1"
                                           :pane-id "w1:p1"
                                           :terminal-id "term_1"}}
                       "reviewer" {:handle {:workspace-id "w1"
                                              :pane-id "w1:p2"
                                              :terminal-id "term_2"}}}}
        run! (fn [& args]
               (swap! commands conj (vec args))
               (if (some #{"split"} args)
                 {:exit 0 :out replacement-json :err ""}
                 {:exit 0 :out "{}" :err ""}))]
    (binding [herdr/*run-process* run!]
      (is (= "w1:p3"
             (:pane-id ((:prepare-role! herdr/adapter) "/tmp/project" state
                        {:role "coder" :worktree-path "/tmp/coder"})))))
    (let [commands (mapv #(if (map? (first %)) (subvec % 1) %) @commands)]
      (is (= ["herdr" "--session" "swarmforge-1"
              "pane" "split" "w1:p1" "--direction" "down"
              "--ratio" "0.5" "--cwd" "/tmp/coder" "--no-focus"]
             (first commands)))
      (is (= ["herdr" "--session" "swarmforge-1"
              "pane" "close" "w1:p1"]
             (last commands)))
      (is (not-any? #{["herdr" "--session" "swarmforge-1"
                       "pane" "close" "w1:p2"]}
                    commands)))))

(deftest failed-herdr-role-replacement-keeps-the-existing-pane
  (let [commands (atom [])
        state {:instance "swarmforge-1"
               :roles {"coder" {:handle {:workspace-id "w1"
                                           :pane-id "w1:p1"
                                           :terminal-id "term_1"}}}}
        run! (fn [& args]
               (swap! commands conj (vec args))
               (if (some #{"split"} args)
                 {:exit 1 :out "" :err "split failed"}
                 {:exit 0 :out "{}" :err ""}))]
    (binding [herdr/*run-process* run!]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"pane split"
                            ((:prepare-role! herdr/adapter) "/tmp/project" state
                             {:role "coder" :worktree-path "/tmp/coder"}))))
    (is (not-any? #(some #{"close"} %) @commands))))

(deftest fourth-herdr-role-splits-the-opposite-column-into-a-two-by-two-grid
  (let [commands (atom [])
        state {:instance "swarmforge-1"
               :roles {"coder" {:handle {:workspace-id "w1" :pane-id "w1:p1"
                                           :terminal-id "term_1" :layout-index 0}}
                       "refactorer" {:handle {:workspace-id "w1" :pane-id "w1:p2"
                                                :terminal-id "term_2" :layout-index 1}}
                       "architect" {:handle {:workspace-id "w1" :pane-id "w1:p3"
                                               :terminal-id "term_3" :layout-index 2}}}}
        run! (fn [& args]
               (swap! commands conj (vec args))
               (if (some #{"split"} args)
                 {:exit 0 :out fourth-pane-json :err ""}
                 {:exit 0 :out "{}" :err ""}))]
    (binding [herdr/*run-process* run!]
      (is (= 3
             (:layout-index
              ((:prepare-role! herdr/adapter) "/tmp/project" state
               {:role "specifier" :worktree-path "/tmp/specifier"})))))
    (let [commands (mapv #(if (map? (first %)) (subvec % 1) %) @commands)]
      (is (some #{["herdr" "--session" "swarmforge-1"
                   "pane" "split" "w1:p2" "--direction" "down"
                   "--ratio" "0.5" "--cwd" "/tmp/specifier" "--no-focus"]}
                commands)))))

(deftest herdr-runtime-constructs-explicitly-scoped-role-commands
  (let [commands (atom [])
        list-calls (atom 0)
        run! (fn [& args]
               (swap! commands conj (vec args))
               (cond
                 (= "--version" (last args)) {:exit 0 :out "herdr 0.7.4\n" :err ""}
                 (= "list" (last args)) (if (= 1 (swap! list-calls inc))
                                          {:exit 1 :out "" :err "not running"}
                                          {:exit 0 :out "{\"result\":{\"workspaces\":[]}}" :err ""})
                 (= "create" (some #{"create"} args)) {:exit 0 :out created-json :err ""}
                 :else {:exit 0 :out "{}" :err ""}))
        spawn! (fn [& args]
                 (swap! commands conj (vec args))
                 :server)]
    (binding [herdr/*run-process* run!
              herdr/*start-process* spawn!
              herdr/*sleep* (constantly nil)]
      (is (= "swarmforge-305419896"
             (herdr/start-session! "/tmp/project" "swarmforge-305419896")))
      (let [handle (herdr/create-role! "/tmp/project" "swarmforge-305419896"
                                       {:role "coder" :display-name "Coder"
                                        :worktree-path "/tmp/project/coder"} [])
            handle (assoc handle :role "coder")]
        (is (= {:workspace-id "w1" :tab-id "w1:t1"
                :pane-id "w1:p1" :terminal-id "term_1"}
               (dissoc handle :role)))
        (herdr/launch-role! "swarmforge-305419896" handle "run coder")
        (herdr/send-line! "swarmforge-305419896" handle "wake up")
        (is (herdr/role-alive? "swarmforge-305419896" handle))
        (herdr/stop-role! "swarmforge-305419896" handle)))
    (let [commands (mapv #(if (map? (first %)) (subvec % 1) %) @commands)]
      (is (every? (fn [command]
                    (or (= ["herdr" "--version"] command)
                        (and (= "herdr" (first command))
                             (= ["--session" "swarmforge-305419896"]
                                (subvec command 1 3)))))
                  commands))
      (is (some #{["herdr" "--session" "swarmforge-305419896"
                   "pane" "run" "w1:p1" "wake up"]}
                commands))
      (is (some #{["herdr" "--session" "swarmforge-305419896"
                   "agent" "rename" "w1:p1" "coder"]}
                commands)))))

(deftest herdr-runtime-builds-integrated-and-direct-attach-commands
  (let [runtime {:project-root "/tmp/project's files"
                 :session "swarmforge-42"}]
    (is (= "cd '/tmp/project'\"'\"'s files' && exec herdr --session 'swarmforge-42'"
           (herdr/attach-command runtime nil)))
    (is (= "cd '/tmp/project'\"'\"'s files' && exec herdr --session 'swarmforge-42' terminal attach 'term_1'"
           (herdr/attach-command runtime {:terminal-id "term_1"})))))

(deftest herdr-runtime-rejects-old-versions-and-malformed-create-responses
  (testing "minimum tested version"
    (binding [herdr/*run-process* (fn [& _] {:exit 0 :out "herdr 0.7.3" :err ""})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"0.7.4 or newer"
                            (herdr/check-version!)))))
  (testing "required identifiers"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"workspace identifiers"
                          (herdr/parse-created-workspace "{\"result\":{}}")))))

(deftest herdr-runtime-propagates-cleanup-failures
  (binding [herdr/*run-process* (fn [& args]
                                 (if (= ["workspace" "list"] (take-last 2 args))
                                   {:exit 0 :out "{\"result\":{\"workspaces\":[]}}" :err ""}
                                   {:exit 1 :out "" :err "stop failed"}))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"pane close"
                          (herdr/stop-role! "swarmforge-1" {:pane-id "w1:p1"})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"session stop"
                          ((:stop! herdr/adapter) "/tmp/project"
                           {:instance "swarmforge-1"} [])))))

(deftest restarting-after-an-externally-deleted-herdr-session-replaces-stale-state
  (let [root (fs/create-temp-dir {:prefix "swarmforge-herdr-stale."})
        session (herdr/session-name root)
        commands (atom [])
        server-started? (atom false)
        run! (fn [& args]
               (swap! commands conj (vec args))
               (cond
                 (= "--version" (last args))
                 {:exit 0 :out "herdr 0.7.4\n" :err ""}

                 (some #{"stop"} args)
                 {:exit 1 :out ""
                  :err "{\"error\":{\"code\":\"session_stop_failed\",\"message\":\"session is not running or cannot be reached: No such file or directory\"}}"}

                 (and (= "list" (last args)) (not @server-started?))
                 {:exit 1 :out "" :err "not running"}

                 :else
                 {:exit 0 :out "{\"result\":{\"workspaces\":[]}}" :err ""}))]
    (try
      (runtime/write-state! root {:version 1 :kind :herdr
                                  :instance session :roles {}})
      (binding [herdr/*run-process* run!
                herdr/*start-process* (fn [& _]
                                        (reset! server-started? true)
                                        {:pid 123})
                herdr/*sleep* (constantly nil)]
        (runtime/start! root {:kind :herdr}))
      (is (= :herdr (:kind (runtime/read-state root))))
      (is (= session (:instance (runtime/read-state root))))
      (is @server-started?)
      (is (some #(some #{"stop"} %) @commands))
      (finally
        (fs/delete-tree root)))))

(deftest restarting-propagates-unrelated-herdr-stop-failures
  (let [root (fs/create-temp-dir {:prefix "swarmforge-herdr-stop-failure."})
        session (herdr/session-name root)]
    (try
      (runtime/write-state! root {:version 1 :kind :herdr
                                  :instance session :roles {}})
      (binding [herdr/*run-process*
                (fn [& args]
                  (if (some #{"stop"} args)
                    {:exit 1 :out ""
                     :err "{\"error\":{\"code\":\"session_stop_failed\",\"message\":\"permission denied\"}}"}
                    {:exit 0 :out "{}" :err ""}))]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"session stop"
                              (runtime/start! root {:kind :herdr}))))
      (finally
        (fs/delete-tree root)))))

(deftest failed-herdr-startup-terminates-the-spawned-server
  (let [stopped (atom [])
        fake-process :server-process]
    (binding [herdr/*run-process* (fn [& args]
                                   (if (= "--version" (last args))
                                     {:exit 0 :out "herdr 0.7.4" :err ""}
                                     {:exit 1 :out "" :err "not ready"}))
              herdr/*start-process* (fn [& _] fake-process)
              herdr/*stop-process* #(swap! stopped conj %)
              herdr/*sleep* (constantly nil)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did not become ready"
                            (herdr/start-session! "/tmp/project" "swarmforge-1"))))
    (is (= [fake-process] @stopped))))

(deftest herdr-runtime-uses-project-specific-stable-session-names
  (let [first-name (herdr/session-name "/tmp/one")
        same-name (herdr/session-name "/tmp/one")
        other-name (herdr/session-name "/tmp/two")]
    (is (= first-name same-name))
    (is (not= first-name other-name))
    (is (str/starts-with? first-name "swarmforge-"))))

(deftest herdr-server-process-is-protected-from-launcher-terminal-hangup
  (let [command (atom nil)
        process-result (atom nil)]
    (binding [herdr/*spawn-process*
              (fn [& args]
                (reset! command (vec args))
                {:exit 0 :out "12345\n" :err ""})]
      (reset! process-result
              (apply herdr/*start-process*
                     ["herdr" "--session" "swarmforge-1" "server"])))
    (is (= ["sh" "-c"
            "nohup \"$@\" </dev/null >/dev/null 2>&1 & echo $!"
            "swarmforge-herdr-server"
            "herdr" "--session" "swarmforge-1" "server"]
           @command))
    (is (= {:pid 12345} @process-result))))

(deftest real-herdr-runtime-lifecycle
  (if-not (= "1" (System/getenv "SWARMFORGE_RUN_HERDR_TESTS"))
    (is true "Set SWARMFORGE_RUN_HERDR_TESTS=1 to exercise the installed Herdr binary")
    (let [first-root (fs/create-temp-dir {:prefix "swarmforge-herdr-real-a."})
          second-root (fs/create-temp-dir {:prefix "swarmforge-herdr-real-b."})
          instances (atom {})]
      (try
        (runtime/start! first-root {:kind :herdr})
        (runtime/start! second-root {:kind :herdr})
        (reset! instances {first-root (:instance (runtime/read-state first-root))
                           second-root (:instance (runtime/read-state second-root))})
        (is (not= (:instance (runtime/read-state first-root))
                  (:instance (runtime/read-state second-root))))
        (runtime/start-role! first-root
                             {:role "coder" :display-name "Coder"
                              :worktree-path first-root}
                             "printf 'swarmforge-herdr-real-ok\\n'")
        (Thread/sleep 250)
        (is (runtime/role-alive? first-root "coder")
            "the pane remains alive after its foreground command exits")
        (let [wakeup-file (fs/path first-root "wakeup-ok")]
          (runtime/send-line! first-root "coder" (str "touch " wakeup-file))
          (Thread/sleep 250)
          (is (fs/exists? wakeup-file)))
        (is (str/includes? (runtime/attach-command first-root nil) "--session"))
        (is (str/includes? (runtime/attach-command first-root "coder") "terminal attach"))
        (finally
          (doseq [root [first-root second-root]]
            (runtime/stop! root)
            (is (not (zero? (:exit (herdr/*run-process*
                                    {:continue true} "herdr" "--session"
                                    (get @instances root)
                                    "workspace" "list"))))
                "cleanup leaves no running named session")
            (is (not (fs/exists? (fs/path root ".swarmforge/runtime.edn"))))
            (fs/delete-tree root)))))))
