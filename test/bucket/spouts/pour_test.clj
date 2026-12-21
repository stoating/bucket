(ns bucket.spouts.pour-test
  "Tests of bucket.spouts.pour, how pour-in combines two values, one deftest
   per function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.spouts.pour :as pour]
            [clojure.test :refer [deftest is testing]]))

(deftest pour-value
  (testing "standard: by the from-value's type"
    (is (= 43 (pour/pour-value inc 42)) "a function is applied")
    (is (= {:a 1 :b 3} (pour/pour-value {:a 1 :b 2} {:b 3})) "maps merge, to wins")
    (is (= [1 2 3] (pour/pour-value [1] '(2 3))) "sequences concatenate into a vector")
    (is (= #{1 2} (pour/pour-value #{1} #{2})) "sets union")
    (is (= [1 2] (pour/pour-value 1 2)) "anything else, [from to]"))
  (testing "edge: nil on either side gives the other"
    (is (= 2 (pour/pour-value nil 2)))
    (is (= {:a 1} (pour/pour-value {:a 1} nil)))
    (is (= [1] (pour/pour-value [1] nil)))
    (is (= 1 (pour/pour-value 1 nil))))
  (testing "edge: a function with nil is called with nil"
    (is (= :called (pour/pour-value (fn [x] (when (nil? x) :called)) nil))))
  (testing "edge: mismatched collections gather"
    (is (= [{:a 1} [2]] (pour/pour-value {:a 1} [2])))
    (is (= [#{1} [2]] (pour/pour-value #{1} [2])))
    (is (= [[1] #{2}] (pour/pour-value [1] #{2})))))

(deftest pour-types
  (testing "standard: the named types"
    (is (= [:auto :stir-in :gather :drop] pour/pour-types))))

(deftest combine
  (testing "standard: each type"
    (is (= [1 2] (pour/combine :auto [1] [2])))
    (is (= 3 (pour/combine :stir-in inc 2)))
    (is (= [1 2] (pour/combine :gather 1 2)))
    (is (= 2 (pour/combine :drop 1 2)))
    (is (= -1 (pour/combine - 1 2))))
  (testing "edge: :stir-in with a from-value that isn't a function throws"
    (is (thrown? ClassCastException (pour/combine :stir-in 1 2)))))

(deftest snapshot
  (let [from (bucket/grab 1 :meta {:a 1})
        snapshot (pour/snapshot from)]
    (testing "standard: to's meta, with from's under :previous-buckets"
      (is (= {:b 2 :previous-buckets [{(:id from) {:a 1}}]} (snapshot {:a 1} {:b 2}))))
    (testing "standard: appended to earlier snapshots"
      (is (= [{"old" {}} {(:id from) {:a 1}}]
             (:previous-buckets (snapshot {:a 1} {:previous-buckets [{"old" {}}]})))))
    (testing "edge: from's meta is what the bucket had, not the meta passed"
      (is (= [{(:id from) {:a 1}}] (:previous-buckets (snapshot {:ignored true} {})))))))
