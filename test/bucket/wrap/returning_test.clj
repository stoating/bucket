(ns bucket.wrap.returning-test
  "Helpers in bucket.wrap.returning."
  (:require [bucket.record :as record]
            [bucket.wrap.returning :as returning]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :as helpers]))

(defn- counted {:bucket/show-return count} [x] [x x])

(deftest show-return-of
  (testing "the var's :bucket/show-return"
    (is (= count (returning/show-return-of #'counted))))
  (testing "else nil: the value itself"
    (is (nil? (returning/show-return-of inc)))))

(deftest passed-on?
  (let [handed [1 2]
        returned-inside (atom handed)]
    (is (returning/passed-on? returned-inside handed) "the very collection")
    (is (not (returning/passed-on? returned-inside [1 2])) "an equal one is not handed up")
    (is (not (returning/passed-on? (atom nil) nil)) "plain values never are")))

(deftest hand-up!
  (let [caller-returns (atom nil)]
    (returning/hand-up! caller-returns :value)
    (is (= :value @caller-returns)))
  (is (nil? (returning/hand-up! nil :value)) "at the top there is no one to tell"))

(deftest view-of
  (is (= 2 (returning/view-of count [1 1])))
  (is (= [1 1] (returning/view-of nil [1 1])))
  (is (thrown? clojure.lang.ExceptionInfo (returning/view-of (fn [_] (throw (ex-info "no" {}))) 1))))

(deftest noted-passed?
  (let [handed [1 1]
        returned-inside (atom handed)]
    (is (returning/noted-passed? returned-inside handed))
    (is (not (returning/noted-passed? returned-inside [1 1])) "an equal value, not the one handed up")))

(deftest return-data
  (let [raw {:kind :return :fn "f" :depth 1 :value nil}]
    (testing "the value as snapshot keeps it, and whether it was handed up"
      (is (= {:kind :return :fn "f" :depth 1 :value {:password '<redacted>}}
             (returning/return-data nil nil raw {:password "p"})))
      (is (true? (:passed? (returning/return-data nil nil (assoc raw :passed? true) [1])))))
    (testing "what the view shows"
      (is (= 2 (:value (returning/return-data nil count raw [1 1])))))
    (testing "the recording function sees the view, and may leave it out"
      (is (= 2 (:value (returning/return-data (fn [entry] entry) count raw [1 1]))))
      (is (nil? (returning/return-data (record/standard :return? false) nil raw 1))))
    (testing "a view that throws records its class only"
      (is (= {:kind :return :fn "f" :depth 1 :value nil :unloggable "ExceptionInfo"}
             (returning/return-data nil (fn [_] (throw (ex-info "no" {}))) raw 2))))))

(deftest return-raw
  (let [handed [1]
        called (helpers/place {:returned-inside (atom handed)})]
    (is (= {:kind :return :fn "f" :depth 1 :value handed :passed? true} (returning/return-raw called "f" handed)))
    (is (= {:kind :return :fn "f" :depth 1 :value [1]} (returning/return-raw called "f" [1])))))
