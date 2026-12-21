(ns bucket.types-test
  "Tests of bucket.types, the malli schemas written as plain data: its
   functions first (standard calls, then edge cases), then checks over every
   type. The types are checked with malli, which only the tests depend on."
  (:require [bucket :as bucket]
            [bucket.types :as types]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]))

(deftest throwable?
  (testing "standard: exceptions and errors"
    (is (true? (types/throwable? (ex-info "x" {}))))
    (is (true? (types/throwable? (AssertionError. "x")))))
  (testing "edge: a message string is not"
    (is (false? (types/throwable? "x")))))

(deftest namespace?
  (testing "standard: a namespace object"
    (is (true? (types/namespace? (the-ns 'bucket.types)))))
  (testing "edge: a namespace's symbol is not"
    (is (false? (types/namespace? 'bucket.types)))))

(deftest not-blank?
  (testing "standard: text with something in it"
    (is (true? (types/not-blank? " a "))))
  (testing "edge: only whitespace, or nothing"
    (is (false? (types/not-blank? "  \t\n")))
    (is (false? (types/not-blank? "")))))

(deftest regex?
  (testing "standard: a regex literal"
    (is (true? (types/regex? #"a+"))))
  (testing "edge: its text is not"
    (is (false? (types/regex? "a+")))))

(deftest bucket-of
  (testing "standard: Bucket with the type of its :value, nil allowed once it failed"
    (is (= [:value [:maybe :int]]
           (->> (types/bucket-of :int)
                (filter (fn [child] (and (vector? child) (= :value (first child)))))
                first))))
  (testing "standard: in use, validating buckets"
    (is (m/validate (types/bucket-of :int) (bucket/grab 1)))
    (is (m/validate (types/bucket-of :int) (bucket/fail (bucket/grab 1) "bad")))
    (is (not (m/validate (types/bucket-of :int) (bucket/grab "one")))))
  (testing "edge: everything else is Bucket's"
    (is (= (remove (fn [child] (and (vector? child) (= :value (first child)))) types/Bucket)
           (remove (fn [child] (and (vector? child) (= :value (first child)))) (types/bucket-of :int))))))

(deftest keyword-options
  (testing "standard: key value pairs, or the options map alone"
    (is (= [:alt
            [:* [:alt [:cat [:= :meta-fn] types/MetaFn] [:cat [:= :continue-if] types/ContinueIf]]]
            [:cat types/PassOptions]]
           (types/keyword-options types/PassOptions))))
  (testing "standard: in use, both forms validate; a wrong value doesn't"
    (let [schema [:cat :any (types/keyword-options [:map [:n {:optional true} :int]])]]
      (is (m/validate schema [:x :n 1]))
      (is (m/validate schema [:x {:n 1}]))
      (is (m/validate schema [:x]))
      (is (not (m/validate schema [:x :n "1"]))))))

(deftest every-type-shows-its-schema
  (testing "standard: each type's docstring ends with its schema (bb types:sync writes it)"
    (doseq [v (vals (ns-publics 'bucket.types))
            :when (not (fn? @v))]
      (is (str/includes? (:doc (meta v)) "\n   Type:\n") (str v "'s docstring ends with its type (bb types:sync)")))))

(deftest every-function-is-typed
  (testing "standard: bucket.types' own functions carry a :malli/schema too"
    (doseq [v (vals (ns-interns 'bucket.types))
            :when (fn? @v)]
      (is (:malli/schema (meta v)) (str v " has a :malli/schema")))))
