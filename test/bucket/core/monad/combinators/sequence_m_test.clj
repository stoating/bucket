(ns bucket.core.monad.combinators.sequence-m-test
  (:require [clojure.test :refer [deftest is testing]]
            [bucket.core.type :as type]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

(deftest sequence-m-success-and-logs
  (testing "values collected in order into a new bucket"
    (let [ms [(monad/pure 1) (monad/pure 2) (monad/pure 3)]
          r (monad/sequence-m ms)]
      (is (not-any? #{(:id r)} (map :id ms)))
      (is (= {:id (:id r) :meta {} :value [1 2 3] :errors [] :logs []} r))))

  (testing "logs accumulated from each item and tagged with its id"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "a"}
          l2 {:depth 0 :time (Instant/parse "2024-01-15T10:30:01Z") :level :info :value "b"}
          m1 (monad/pure :x :logs [l1])
          m2 (monad/pure :y :logs [l2])
          r (monad/sequence-m [m1 m2])]
      (is (= [:x :y] (:value r)))
      (is (= [(assoc l1 :bucket (:id m1)) (assoc l2 :bucket (:id m2))] (:logs r))))))

(deftest sequence-m-collects-errors
  (testing "all errors are collected and the result fails"
    (let [e1 (monad/pure nil :errors [{:message "bad"}])
          e2 (monad/pure nil :errors [{:message "worse"}])
          r (monad/sequence-m [(monad/pure 1) e1 (monad/pure 3) e2])]
      (is (type/failed? r))
      (is (= [{:kind :reported :message "bad" :bucket (:id e1)} {:kind :reported :message "worse" :bucket (:id e2)}] (:errors r)))
      (is (= [1 nil 3 nil] (:value r))))))
