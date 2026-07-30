(ns swarmforge.shared-articles-test
  (:require [babashka.fs :as fs]
            [clojure.test :refer [deftest is]]
            [shared-articles :as shared-articles]))

(defn- write-file [path content]
  (fs/create-dirs (fs/parent path))
  (spit (str path) content))

(deftest installs-missing-shared-articles-without-overwriting-local-overrides
  (let [root (fs/create-temp-dir {:prefix "swarmforge-shared-articles-test."})
        source (fs/path root "shared")
        target (fs/path root "project" "swarmforge" "constitution" "articles")]
    (try
      (write-file (fs/path source "engineering.prompt") "shared engineering")
      (write-file (fs/path source "workflow.prompt") "shared workflow")
      (write-file (fs/path source "nested" "review.prompt") "shared review")
      (write-file (fs/path target "engineering.prompt") "local override")
      (write-file (fs/path target "nested") "local subtree override")
      (shared-articles/install-missing! source target)
      (is (= "local override"
             (slurp (str (fs/path target "engineering.prompt")))))
      (is (= "shared workflow"
             (slurp (str (fs/path target "workflow.prompt")))))
      (is (= "local subtree override"
             (slurp (str (fs/path target "nested")))))
      (finally
        (fs/delete-tree root)))))

(deftest installs-shared-articles-into-dedicated-role-worktrees
  (let [root (fs/create-temp-dir {:prefix "swarmforge-shared-project-test."})
        source (fs/path root "shared")
        project (fs/path root "project")
        role-worktree (fs/path project ".worktrees" "coder")]
    (try
      (write-file (fs/path source "workflow.prompt") "shared workflow")
      (shared-articles/install-for-role-worktrees!
       source
       [{:worktree-name "coder" :worktree-path role-worktree}
        {:worktree-name "master" :worktree-path project}])
      (is (= "shared workflow"
             (slurp (str (fs/path role-worktree "swarmforge" "constitution"
                                  "articles" "workflow.prompt")))))
      (is (not (fs/exists? (fs/path project "swarmforge" "constitution"
                                    "articles" "workflow.prompt"))))
      (finally
        (fs/delete-tree root)))))
