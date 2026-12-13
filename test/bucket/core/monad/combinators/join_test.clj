(ns bucket.core.monad.combinators.join-test
  (:require [bucket :as bucket]
            [clojure.test :refer [deftest is testing]]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

(deftest join-basic
  (testing "nested value flattened"
    (let [monad-one (monad/pure 42)
          monad-two (monad/pure monad-one)
          res (monad/join monad-two)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 42
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value {:id (:id monad-one)
                       :meta {}
                       :value 42
                       :errors []
                       :logs []}
              :errors []
              :logs []}
             monad-two))
      (is (= {:id (:id monad-two)
              :meta {}
              :value 42
              :errors []
              :logs []}
             res)
          "join extracts inner value from nested monad")))

  (testing "logs merged outer then inner"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "outer"}
          l2 {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "inner"}
          monad-one (monad/pure :ok :logs [l2])
          monad-two (monad/pure monad-one :logs [l1])
          res (monad/join monad-two)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value :ok
              :errors []
              :logs [l2]}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value {:id (:id monad-one)
                       :meta {}
                       :value :ok
                       :errors []
                       :logs [l2]}
              :errors []
              :logs [l1]}
             monad-two))
      (is (= {:id (:id monad-two)
              :meta {}
              :value :ok
              :errors []
              :logs [l1 l2]}
             res)
          "join concatenates outer logs before inner logs"))))

(deftest join-errors
  (testing "outer error returned as-is"
    (let [err (bucket/grab nil :errors [{:message "boom"}])
          r (monad/join err)]
      (is (= err r)
          "join returns outer error without unwrapping")))

  (testing "inner error surfaces with outer logs"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "before"}
          inner (bucket/grab nil :errors [{:message "bad"}])
          res (monad/join (monad/pure inner :logs [l]))]
      (is (= {:id (:id res)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "bad"}]
              :logs [l]}
             res)
          "join surfaces inner error while preserving outer logs"))))
