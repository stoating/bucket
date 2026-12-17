(ns bucket.core.monad.lift-test
  (:require [test-helpers :refer [without-skips]]
            [bucket :as bucket]
            [clojure.test :refer [deftest is testing]]
            [bucket.core.monad :as monad]))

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
          r (without-skips (f err))]
      (is (= err r)
          "lifted function short-circuits on error"))))
