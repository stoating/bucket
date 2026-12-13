(ns bucket.core.monad.bind-test
  (:require [bucket :as bucket]
            [bucket.core.step :as step]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

;; The monad laws hold up to skip logs; these tests check the bare operations.
(use-fixtures :each (fn [t] (binding [step/*log-skips?* false] (t))))

(deftest bind-basic
  (testing "single monadic step"
    (let [monad-one (monad/pure 5)
          res (monad/bind monad-one (fn [x] (monad/pure (* x 2))))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 5
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-one)
              :meta {}
              :value 10
              :errors []
              :logs []}
             res)
          "bind chains monadic computation")))

  (testing "multiple bind steps chained"
    (let [monad-one (monad/pure "hi")
          res (-> monad-one
                  (monad/bind (fn [s] (monad/pure (str s " there"))))
                  (monad/bind (fn [s] (monad/pure (.toUpperCase s)))))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value "hi"
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-one)
              :meta {}
              :value "HI THERE"
              :errors []
              :logs []}
             res)
          "bind supports sequential monadic operations"))))

(deftest bind-logs
  (testing "logs accumulated through bind"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "a"}
          l2 {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "b"}
          res (-> (monad/pure 5 :logs [l1])
                  (monad/bind (fn [x] (monad/pure (+ x 7) :logs [l2]))))]
      (is (= {:id (:id res)
              :meta {}
              :value 12
              :errors []
              :logs [l1 l2]}
             res)
          "bind concatenates logs from both steps"))))

(deftest bind-errors
  (testing "error stops computation"
    (let [err (bucket/grab nil :errors [{:message "bad"}])
          res (monad/bind err (fn [_] (monad/pure :never)))]
      (is (= err res)
          "bind short-circuits on error without calling function")))

  (testing "error with prior logs retained"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "pre"}
          res (-> (monad/pure 1 :logs [l])
                  (monad/bind (fn [_] (bucket/grab nil :errors [{:message "boom"}]))))]
      (is (= {:id (:id res)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "boom"}]
              :logs [l]}
             res)
          "bind preserves logs from steps before error"))))
