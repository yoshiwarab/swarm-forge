#!/usr/bin/env bb

(load-file (str (.getParent (java.io.File. *file*)) "/runtimes/tmux.clj"))

(ns swarm-runtime
  (:require [runtimes.tmux :as tmux]))

(defn usage []
  (binding [*out* *err*]
    (println "Usage: swarm-runtime.bb list-roles <tmux-socket>")
    (println "       swarm-runtime.bb stop-roles <tmux-socket> [session ...]"))
  (System/exit 1))

(defn -main [& args]
  (let [[command socket & sessions] args
        runtime {:socket socket}]
    (when-not (and command socket)
      (usage))
    (case command
      "list-roles" (doseq [session (tmux/list-roles runtime)]
                     (println session))
      "stop-roles" (doseq [session sessions]
                      (tmux/stop-role! runtime session))
      (usage))))

(apply -main *command-line-args*)
