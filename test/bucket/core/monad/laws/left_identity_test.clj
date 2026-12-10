(ns bucket.core.monad.laws.left-identity-test
  (:require [bucket :as bucket]
            [clojure.test :refer [deftest is testing]]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

(deftest left-identity
  (testing "pure a >>= f equals f a"
    (let [f (fn [x] (monad/pure (* x 2)))
          monad-one (monad/pure 21)
          left (monad/bind monad-one f)
          right (f 21)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 21
              :errors []
              :logs []}
             monad-one))
      (is (not= (:id left) (:id right)))
      (is (= (select-keys right [:value :errors :logs :meta])
             (select-keys left [:value :errors :logs :meta])))
      (is (= {:id (:id left)
              :meta {}
              :value 42
              :errors []
              :logs []}
             left)
          "left identity law: binding pure value to f is equivalent to applying f")))

  (testing "left identity with logs and errors"
    (let [l {:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "run"}
          f-ok (fn [s] (monad/pure (str s "!") :logs [l]))
          f-bad (fn [_] (bucket/grab nil :errors [{:message "bad"}]))
          monad-one (monad/pure "x")
          monad-two (monad/pure :x)
          r-ok (monad/bind monad-one f-ok)
          r-bad (monad/bind monad-two f-bad)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value "x"
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value :x
              :errors []
              :logs []}
             monad-two))
      (is (= {:id (:id r-ok)
              :meta {}
              :value "x!"
              :errors []
              :logs [l]}
             r-ok))
      (is (= (select-keys (f-bad :x) [:value :errors :logs :meta])
             (select-keys r-bad [:value :errors :logs :meta]))
          "left identity holds for both success and error cases"))))
