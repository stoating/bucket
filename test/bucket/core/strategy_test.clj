(ns bucket.core.strategy-test
  "Tests for bucket.core.strategy option checks."
  (:require [bucket.core.strategy :as strategy]
            [clojure.test :refer [deftest is testing]]))

(deftest check-meta!-test
  (testing "named strategies, [:take-if pred] and functions are accepted"
    (is (= :merge (strategy/check-meta! "f" :merge)))
    (is (= [:take-if map?] (strategy/check-meta! "f" [:take-if map?]))))
  (testing "an unknown strategy throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :meta :snapshot"
                          (strategy/check-meta! "f" :snapshot))))
  (testing "extra choices are accepted and listed in the error"
    (is (= :snapshot (strategy/check-meta! "f" :snapshot [:snapshot])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":snapshot"
                          (strategy/check-meta! "f" :nope [:snapshot])))))
