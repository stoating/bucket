(ns bucket.core.monad.lift-test
  (:require [bucket :as bucket]
            [bucket.core.step :as step]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [bucket.core.monad :as monad]))

;; The monad laws hold up to skip logs; these tests check the bare operations.
(use-fixtures :each (fn [t] (binding [step/*log-skips?* false] (t))))

(deftest lift-basic
  (testing "lifted function applied"
    (let [f (monad/lift (fn [x] (str x "!")))
          r (f (monad/pure "A"))]
      (is (= {:id (:id r)
              :meta {}
              :value "A!"
              :errors []
              :logs []}
             r)
          "lift creates a monadic function from a regular function")))

  (testing "lifted function on error"
    (let [err (bucket/grab nil :errors [{:message "nope"}])
          f (monad/lift inc)
          r (f err)]
      (is (= err r)
          "lifted function short-circuits on error"))))
