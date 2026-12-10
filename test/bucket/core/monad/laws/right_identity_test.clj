(ns bucket.core.monad.laws.right-identity-test
  (:require [bucket :as bucket]
            [bucket.core.step :as step]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

;; The monad laws hold up to skip logs; these tests check the bare operations.
(use-fixtures :each (fn [t] (binding [step/*log-skips?* false] (t))))

(deftest right-identity
  (testing "m >>= pure equals m (success case)"
    (let [l {:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "ok"}
          monad-one (monad/pure {:a 1} :logs [l])
          r (monad/bind monad-one monad/pure)]
      (is (= (select-keys monad-one [:value :errors :logs :meta])
             (select-keys r [:value :errors :logs :meta])))
      (is (= {:id (:id r)
              :meta {}
              :value {:a 1}
              :errors []
              :logs [l]}
             r)
          "right identity law: binding to pure preserves the monad")))

  (testing "m >>= pure equals m (error case)"
    (let [err (bucket/grab nil :errors [{:message "bad"}])
          r (monad/bind err monad/pure)]
      (is (= err r)
          "right identity holds for error cases"))))
