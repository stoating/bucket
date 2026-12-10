(ns bucket.core.monad.fmap-test
  (:require [bucket :as bucket]
            [bucket.core.step :as step]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

;; The monad laws hold up to skip logs; these tests check the bare operations.
(use-fixtures :each (fn [t] (binding [step/*log-skips?* false] (t))))

(deftest fmap-basic
  (testing "value transformed"
    (let [monad-one (monad/pure 10)
          result (monad/fmap monad-one (fn [x] (* x 2)))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 10
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-one)
              :meta {}
              :value 20
              :errors []
              :logs []}
             result)
          "fmap applies function to wrapped value")))

  (testing "logs preserved during transform"
    (let [l {:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "x"}
          monad-one (monad/pure "abc" :logs [l])
          result (monad/fmap monad-one count)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value "abc"
              :errors []
              :logs [l]}
             monad-one))
      (is (= {:id (:id monad-one)
              :meta {}
              :value 3
              :errors []
              :logs [l]}
             result)
          "fmap preserves logs while transforming value"))))

(deftest fmap-errors
  (testing "error bypasses function"
    (let [err (bucket/grab nil :errors [{:message "bad"}])]
      (is (= err (monad/fmap err inc))
          "fmap short-circuits on error without applying function"))))

