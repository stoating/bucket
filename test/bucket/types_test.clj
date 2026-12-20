(ns bucket.types-test
  (:require [bucket.types :as types]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(deftest bucket-of
  (is (= [:value [:maybe :int]]
         (->> (types/bucket-of :int)
              (filter (fn [child] (and (vector? child) (= :value (first child)))))
              first))))

(deftest keyword-options
  (is (= [:alt
          [:* [:alt [:cat [:= :meta-fn] types/MetaFn] [:cat [:= :continue-if] types/ContinueIf]]]
          [:cat types/PassOptions]]
         (types/keyword-options types/PassOptions))
      "key value pairs, or the options map alone"))

(deftest predicates
  (is (types/throwable? (ex-info "x" {})))
  (is (not (types/throwable? "x")))
  (is (types/namespace? (the-ns 'bucket.types)))
  (is (not (types/namespace? 'bucket.types)))
  (is (types/not-blank? " a "))
  (is (not (types/not-blank? "  "))))

(deftest every-type-shows-its-schema
  (doseq [v (vals (ns-publics 'bucket.types))
          :when (not (fn? @v))]
    (is (str/includes? (:doc (meta v)) "\n   Type:\n") (str v "'s docstring ends with its type (bb types:sync)"))))

(deftest every-function-is-typed
  (doseq [v (vals (ns-interns 'bucket.types))
          :when (fn? @v)]
    (is (:malli/schema (meta v)) (str v " has a :malli/schema"))))
