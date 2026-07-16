#!/usr/bin/env bb

(load-file (str (.getParent (java.io.File. *file*)) "/runtimes/tmux.clj"))
(load-file (str (.getParent (java.io.File. *file*)) "/runtimes/herdr.clj"))
(load-file (str (.getParent (java.io.File. *file*)) "/swarm_runtime.clj"))

(ns swarm-runtime-cli
  (:require [runtimes.tmux :as tmux]
            [swarm-runtime :as runtime]))

(defn usage []
  (binding [*out* *err*]
    (println "Usage: swarm-runtime.bb list-roles <tmux-socket>")
    (println "       swarm-runtime.bb stop-roles <tmux-socket> [session ...]")
    (println "       swarm-runtime.bb stop <project-root>"))
  (System/exit 1))

(defn -main [& args]
  (let [[command socket & sessions] args
        tmux-runtime {:socket socket}]
    (when-not (and command socket)
      (usage))
    (case command
      "list-roles" (doseq [session (tmux/list-roles tmux-runtime)]
                     (println session))
      "stop-roles" (doseq [session sessions]
                      (tmux/stop-role! tmux-runtime session))
      "stop" (runtime/stop! socket)
      (usage))))

(apply -main *command-line-args*)
