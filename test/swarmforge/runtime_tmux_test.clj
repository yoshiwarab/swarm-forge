(ns swarmforge.runtime-tmux-test
  (:require [clojure.test :refer [deftest is testing]]
            [runtimes.tmux :as tmux]))

(deftest tmux-runtime-constructs-role-lifecycle-commands
  (let [commands (atom [])
        run! (fn [& args]
               (swap! commands conj (vec args))
               {:exit 0 :out "" :err ""})
        runtime {:project-root "/tmp/project's files"
                 :socket "/tmp/swarm forge/runtime.sock"
                 :pane-base-index 1}]
    (binding [tmux/*run-process* run!]
      (tmux/create-role! runtime "swarmforge-coder" "Coder" "swarm")
      (tmux/send-command! runtime "swarmforge-coder" "Coder" "echo ready")
      (tmux/stop-role! runtime "swarmforge-coder"))
    (is (= [["tmux" "-S" "/tmp/swarm forge/runtime.sock"
             "new-session" "-d" "-s" "swarmforge-coder" "-n" "swarm"]
            ["tmux" "-S" "/tmp/swarm forge/runtime.sock"
             "rename-window" "-t" "swarmforge-coder:swarm" "Coder"]
            ["tmux" "-S" "/tmp/swarm forge/runtime.sock"
             "set-window-option" "-t" "swarmforge-coder:Coder" "allow-rename" "off"]
            ["tmux" "-S" "/tmp/swarm forge/runtime.sock"
             "send-keys" "-t" "swarmforge-coder:Coder.1" "echo ready" "Enter"]
            [{:continue true} "tmux" "-S" "/tmp/swarm forge/runtime.sock"
             "kill-session" "-t" "swarmforge-coder"]]
           @commands))))

(deftest tmux-runtime-constructs-opaque-attach-command
  (is (= "cd '/tmp/project'\"'\"'s files' && exec tmux -S '/tmp/swarm forge/runtime.sock' attach-session -t 'swarmforge-coder'"
         (tmux/attach-command {:project-root "/tmp/project's files"
                               :socket "/tmp/swarm forge/runtime.sock"}
                              "swarmforge-coder"))))

(deftest tmux-runtime-sends-literal-input-with-compatible-enter-sequences
  (let [commands (atom [])
        sleeps (atom [])
        run! (fn [& args]
               (swap! commands conj (vec args))
               {:exit 0 :out "" :err ""})]
    (binding [tmux/*run-process* run!
              tmux/*sleep* #(swap! sleeps conj %)]
      (tmux/send-line! {:socket "/tmp/runtime.sock"}
                       "swarmforge-coder"
                       "mail with 'quotes' and spaces"))
    (is (= [["tmux" "-S" "/tmp/runtime.sock" "send-keys" "-t"
             "swarmforge-coder" "-l" "mail with 'quotes' and spaces"]
            ["tmux" "-S" "/tmp/runtime.sock" "send-keys" "-t"
             "swarmforge-coder" "C-m"]
            ["tmux" "-S" "/tmp/runtime.sock" "send-keys" "-t"
             "swarmforge-coder" "C-j"]]
           @commands))
    (is (= [150 50] @sleeps))))

(deftest tmux-runtime-detects-configured-base-indexes
  (let [commands (atom [])
        run! (fn [& args]
               (swap! commands conj (vec args))
               (cond
                 (= "base-index" (last args)) {:exit 0 :out "1\n" :err ""}
                 (= "pane-base-index" (last args)) {:exit 0 :out "2\n" :err ""}
                 :else {:exit 0 :out "" :err ""}))
        runtime {:socket "/tmp/runtime.sock"
                 :socket-dir "/tmp"
                 :window-base-index 0
                 :pane-base-index 0}]
    (binding [tmux/*run-process* run!]
      (is (= (assoc runtime :window-base-index 1 :pane-base-index 2)
             (tmux/detect-base-indexes runtime))))
    (is (= [[{:continue true} "tmux" "-S" "/tmp/runtime.sock" "info"]
            [{:continue true} "tmux" "-S" "/tmp/runtime.sock"
             "show-options" "-gqv" "base-index"]
            [{:continue true} "tmux" "-S" "/tmp/runtime.sock"
             "show-options" "-gwqv" "pane-base-index"]]
           @commands))))
