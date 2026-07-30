(ns worktree-bootstrap
  (:require [babashka.fs :as fs]
            [babashka.process :as process]))

(defn- dedicated-worktree? [{:keys [worktree-name]}]
  (not (contains? #{"master" "none"} worktree-name)))

(defn run! [project-root roles]
  (let [project-root (fs/absolutize (fs/path project-root))
        hook (fs/path project-root "swarmforge" "worktree-bootstrap")]
    (when (fs/exists? hook)
      (when-not (fs/executable? hook)
        (throw (ex-info (str "Worktree bootstrap hook is not executable: " hook)
                        {:hook hook})))
      (doseq [{:keys [role worktree-path]} (filter dedicated-worktree? roles)
              :let [worktree-path (fs/absolutize (fs/path worktree-path))]]
        (process/sh {:dir (str worktree-path)}
                    (str hook) role (str worktree-path)))))
  nil)
