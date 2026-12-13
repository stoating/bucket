(ns bucket.core.monad.combinators.kleisli-composition-test
  (:require [bucket :as bucket]
            [bucket.core.step :as step]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [bucket.core.monad :as monad]))

;; The monad laws hold up to skip logs; these tests check the bare operations.
(use-fixtures :each (fn [t] (binding [step/*log-skips?* false] (t))))

(deftest kleisli-basic
  (testing "two functions composed"
    (let [f (fn [x] (monad/pure (+ x 5)))
          g (fn [x] (monad/pure (* x 2)))
          h (monad/>> f g)
          r (h 3)]
      (is (= {:id (:id r)
              :meta {}
              :value 16
              :errors []
              :logs []}
             r)
          ">> composes monadic functions left-to-right")))

  (testing "identity law with pure"
    (let [f (fn [x] (monad/pure (* x 2)))
          h (monad/>> f monad/pure)
          r1 (f 10)
          r2 (h 10)]
      (is (= (select-keys r1 [:value :errors :logs :meta])
             (select-keys r2 [:value :errors :logs :meta]))
          ">> f pure behaves the same as f alone"))))

(deftest kleisli-errors
  (testing "first function error stops composition"
    (let [bad (fn [_] (bucket/grab nil :errors [{:message "bad"}]))
          never (fn [_] (monad/pure :never))
          h (monad/>> bad never)
          r (h :x)]
      (is (= {:id (:id r)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "bad"}]
              :logs []}
             r)
          ">> short-circuits on first error without calling subsequent functions"))))
