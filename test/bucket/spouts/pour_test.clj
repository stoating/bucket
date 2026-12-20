(ns bucket.spouts.pour-test
  "Tests for bucket.spouts.pour helpers."
  (:require [bucket :as bucket]
            [bucket.spouts.pour :as pour]
            [clojure.test :refer [deftest is testing]]))

(deftest snapshot
  (let [from (bucket/grab 1 :meta {:a 1})
        snapshot (pour/snapshot from)]
    (testing "to's meta, with from's under :previous-buckets"
      (is (= {:b 2 :previous-buckets [{(:id from) {:a 1}}]} (snapshot {:a 1} {:b 2}))))
    (testing "appended to earlier snapshots"
      (is (= [{"old" {}} {(:id from) {:a 1}}]
             (:previous-buckets (snapshot {:a 1} {:previous-buckets [{"old" {}}]})))))))
