(ns bucket.wrap.returning-test
  "Tests of bucket.wrap.returning, the returning: entry, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket.record :as record]
            [bucket.wrap.returning :as returning]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :as helpers]))

(defn- counted {:bucket/show-return count} [x] [x x])

(deftest show-return-of
  (testing "standard: the var's :bucket/show-return"
    (is (= count (returning/show-return-of #'counted))))
  (testing "edge: a function without one: nil (the value itself is shown)"
    (is (nil? (returning/show-return-of inc)))))

(deftest passed-on?
  (let [handed [1 2]
        returned-inside (atom handed)]
    (testing "standard: the very collection a nested call returned"
      (is (true? (returning/passed-on? returned-inside handed))))
    (testing "edge: an equal one is not handed up; plain values never are"
      (is (false? (returning/passed-on? returned-inside [1 2])))
      (is (false? (returning/passed-on? (atom nil) nil))))))

(deftest hand-up!
  (testing "standard: the caller's atom gets the value"
    (let [caller-returns (atom nil)]
      (returning/hand-up! caller-returns :value)
      (is (= :value @caller-returns))))
  (testing "edge: at the top there is no one to tell"
    (is (nil? (returning/hand-up! nil :value)))))

(deftest view-of
  (testing "standard: what the view shows of the value"
    (is (= 2 (returning/view-of count [1 1]))))
  (testing "edge: no view: the value"
    (is (= [1 1] (returning/view-of nil [1 1]))))
  (testing "edge: a view that throws, throws"
    (is (thrown? clojure.lang.ExceptionInfo (returning/view-of (fn [_] (throw (ex-info "no" {}))) 1)))))

(deftest noted-passed?
  (let [handed [1 1]
        returned-inside (atom handed)]
    (testing "standard: the value handed up"
      (is (true? (returning/noted-passed? returned-inside handed))))
    (testing "edge: an equal value, not the one handed up"
      (is (false? (returning/noted-passed? returned-inside [1 1]))))))

(deftest return-data
  (let [raw {:kind :return :fn "f" :depth 1 :value nil}]
    (testing "standard: the value as snapshot keeps it, and whether it was handed up"
      (is (= {:kind :return :fn "f" :depth 1 :value {:password '<redacted>}}
             (returning/return-data nil nil raw {:password "p"})))
      (is (true? (:passed? (returning/return-data nil nil (assoc raw :passed? true) [1])))))
    (testing "standard: what the view shows"
      (is (= 2 (:value (returning/return-data nil count raw [1 1])))))
    (testing "standard: the recording function sees the view, and may leave it out"
      (is (= 2 (:value (returning/return-data (fn [entry] entry) count raw [1 1]))))
      (is (nil? (returning/return-data (record/standard :return? false) nil raw 1))))
    (testing "edge: a view that throws records its class only"
      (is (= {:kind :return :fn "f" :depth 1 :value nil :unloggable "ExceptionInfo"}
             (returning/return-data nil (fn [_] (throw (ex-info "no" {}))) raw 2))))))

(deftest return-raw
  (let [handed [1]
        called (helpers/place {:returned-inside (atom handed)})]
    (testing "standard: the returning: entry before it is recorded"
      (is (= {:kind :return :fn "f" :depth 1 :value [1]} (returning/return-raw called "f" [1]))))
    (testing "edge: the value a nested call handed up is noted"
      (is (= {:kind :return :fn "f" :depth 1 :value handed :passed? true} (returning/return-raw called "f" handed))))))

