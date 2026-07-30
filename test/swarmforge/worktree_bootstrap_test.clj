(ns swarmforge.worktree-bootstrap-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [worktree-bootstrap :as bootstrap]))

(deftest executable-project-hook-runs-once-for-each-dedicated-role-worktree
  (let [root (fs/create-temp-dir {:prefix "swarmforge-bootstrap-test."})
        hook (fs/path root "swarmforge" "worktree-bootstrap")
        coder-worktree (fs/path root ".worktrees" "coder")]
    (try
      (fs/create-dirs (fs/parent hook))
      (fs/create-dirs coder-worktree)
      (spit (str hook)
            (str "#!/bin/sh\n"
                 "printf '%s\\n%s\\n%s\\n' \"$PWD\" \"$1\" \"$2\" "
                 "> \"$2/bootstrap-call\"\n"))
      (process/sh "chmod" "+x" (str hook))
      (bootstrap/run!
       root
       [{:role "coder" :worktree-name "coder" :worktree-path coder-worktree}
        {:role "specifier" :worktree-name "master" :worktree-path root}])
      (is (= [(str (fs/absolutize coder-worktree))
              "coder"
              (str (fs/absolutize coder-worktree))]
             (-> (fs/path coder-worktree "bootstrap-call")
                 str
                 slurp
                 str/split-lines)))
      (is (not (fs/exists? (fs/path root "bootstrap-call"))))
      (finally
        (fs/delete-tree root)))))
