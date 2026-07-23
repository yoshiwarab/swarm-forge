(ns swarmforge.handoff-daemon-test
  (:require [clojure.test :refer [deftest is testing]]
            [handoff-daemon :as daemon]))

(defn options [states warnings commands]
  {:spawn! (fn [command]
             (swap! commands conj command)
             {:states (atom (get states command))})
   :alive? #(boolean (first @(:states %)))
   :ready? (fn [] false)
   :sleep! (fn [_])
   :stop! (fn [_])
   :attempts 0
   :interval-ms 0
   :warn! #(swap! warnings conj %)
   :inhibited-command ["systemd-inhibit" "handoffd.bb"]
   :direct-command ["handoffd.bb"]})

(deftest exited-inhibitor-is-not-mistaken-for-daemon-readiness
  (let [warnings (atom [])
        commands (atom [])
        opts (assoc (options {["systemd-inhibit" "handoffd.bb"] [false]
                              ["handoffd.bb"] [true]}
                             warnings commands)
                    :ready? (constantly false))]
    (is (thrown? clojure.lang.ExceptionInfo (daemon/start! opts)))
    (is (= [["systemd-inhibit" "handoffd.bb"] ["handoffd.bb"]] @commands))
    (is (not (empty? @warnings)))))

(deftest inhibitor-access-denied-falls-back-and-direct-launch-succeeds
  (let [warnings (atom [])
        commands (atom [])
        opts (assoc (options {["systemd-inhibit" "handoffd.bb"] [false]
                              ["handoffd.bb"] [true]}
                             warnings commands)
                    :attempts 1
                    :ready? (let [calls (atom 0)]
                              #(>= (swap! calls inc) 2)))]
    (is (false? (:sleep-prevention? (daemon/start! opts))))
    (is (= [["systemd-inhibit" "handoffd.bb"] ["handoffd.bb"]] @commands))
    (is (= 1 (count @warnings)))))

(deftest both-inhibited-and-direct-launch-fail-clearly
  (let [warnings (atom [])
        commands (atom [])
        opts (options {["systemd-inhibit" "handoffd.bb"] [false]
                       ["handoffd.bb"] [false]}
                      warnings commands)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"both sleep-prevented and direct"
                          (daemon/start! opts)))
    (is (= 1 (count @warnings)))))
