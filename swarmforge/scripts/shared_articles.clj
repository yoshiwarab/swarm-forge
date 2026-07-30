(ns shared-articles
  (:require [babashka.fs :as fs]))

(defn install-missing! [source-dir target-dir]
  (when (and (fs/directory? source-dir)
             (or (not (fs/exists? target-dir))
                 (fs/directory? target-dir)))
    (fs/create-dirs target-dir)
    (doseq [source (fs/list-dir source-dir)]
      (let [target (fs/path target-dir (fs/file-name source))]
        (if (fs/directory? source)
          (install-missing! source target)
          (when (and (fs/regular-file? source)
                     (not (fs/exists? target)))
            (fs/copy source target))))))
  nil)

(defn- articles-dir [project-root]
  (fs/path project-root "swarmforge" "constitution" "articles"))

(defn- dedicated-worktree? [{:keys [worktree-name]}]
  (not (contains? #{"master" "none"} worktree-name)))

(defn install-for-role-worktrees! [source-dir roles]
  (doseq [root (->> roles
                    (filter dedicated-worktree?)
                    (map :worktree-path)
                    (map #(fs/absolutize (fs/path %)))
                    distinct)]
    (install-missing! source-dir (articles-dir root)))
  nil)
