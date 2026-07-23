(ns swarmforge.handoff-delivery-test
  (:require [babashka.fs :as fs]
            [clojure.test :refer [deftest is]]
            [handoff-delivery :as delivery]))

(defn write-handoff! [root]
  (let [path (fs/path root "sender/.swarmforge/handoffs/outbox/task.handoff")]
    (fs/create-dirs (fs/parent path))
    (spit (str path) "id: task\nfrom: sender\nto: receiver\n\nDo work.\n")
    path))

(deftest notification-failure-remains-retryable-without-duplicate-inbox-copy
  (let [root (fs/create-temp-dir {:prefix "handoff-delivery."})
        source (write-handoff! root)
        receiver (fs/path root "receiver")
        notifications (atom 0)
        fail-notification? (atom true)
        sender (fs/path root "sender")
        sent-dir (fs/path sender ".swarmforge/handoffs/sent")
        failed-dir (fs/path sender ".swarmforge/handoffs/failed")
        logs (atom [])
        opts {:roles {"sender" {:worktree-path (str (fs/path root "sender"))}
                      "receiver" {:worktree-path (str receiver)}}
              :sender-role "sender"
              :path source
              :now (constantly "2026-07-23T00:00:00Z")
              :notify! (fn [_]
                         (swap! notifications inc)
                         (when @fail-notification?
                           (throw (ex-info "Herdr unavailable" {}))))
              :move-sent! (fn [_ path]
                            (fs/create-dirs sent-dir)
                            (fs/move path (fs/path sent-dir (fs/file-name path))))
              }
        process-options {:deliver-options opts
                         :fail! (fn [path _]
                                  (fs/create-dirs failed-dir)
                                  (fs/move path (fs/path failed-dir (fs/file-name path))))
                         :log! #(swap! logs conj %&)}
        inbox (fs/path receiver ".swarmforge/handoffs/inbox/new")]
    (try
      (is (= :retry-pending (delivery/process! process-options)))
      (is (fs/exists? source))
      (is (empty? (fs/glob failed-dir "*.handoff")))
      (is (= 1 (count (fs/glob inbox "*.handoff"))))
      (reset! fail-notification? false)
      (is (= :delivered (delivery/process! process-options)))
      (is (= 2 @notifications))
      (is (not (fs/exists? source)))
      (is (= 1 (count (fs/glob sent-dir "*.handoff"))))
      (is (= 1 (count (fs/glob inbox "*.handoff"))))
      (finally
        (fs/delete-tree root)))))

(deftest permanent-recipient-errors-happen-before-any-inbox-write
  (let [root (fs/create-temp-dir {:prefix "handoff-validation."})
        source (write-handoff! root)
        receiver (fs/path root "receiver")
        sender (fs/path root "sender")
        failed-dir (fs/path sender ".swarmforge/handoffs/failed")
        options {:roles {"sender" {:worktree-path (str sender)}
                         "receiver" {:worktree-path (str receiver)}}
                 :sender-role "sender"
                 :path source
                 :now (constantly "2026-07-23T00:00:00Z")
                 :notify! (fn [_])
                 :move-sent! (fn [_ _])}]
    (try
      (spit (str source)
            "id: task\nfrom: sender\nto: receiver,missing\n\nDo work.\n")
      (is (= :failed
             (delivery/process!
              {:deliver-options options
               :fail! (fn [path _]
                        (fs/create-dirs failed-dir)
                        (fs/move path (fs/path failed-dir (fs/file-name path))))
               :log! (fn [& _])})))
      (is (not (fs/exists? source)))
      (is (= 1 (count (fs/glob failed-dir "*.handoff"))))
      (is (empty? (fs/glob (fs/path receiver ".swarmforge/handoffs/inbox/new")
                           "*.handoff")))
      (finally
        (fs/delete-tree root)))))
