(ns bucket.core.monad.laws.associativity-test
  (:require [bucket :as bucket]
            [clojure.test :refer [deftest is testing]]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

(deftest associativity
  (testing "(m >>= f) >>= g equals m >>= (λx. f x >>= g)"
    (let [monad-one (monad/pure 5)
          f (fn [x] (monad/pure (+ x 10)))
          g (fn [x] (monad/pure (* x 3)))
          left (-> monad-one
                   (monad/bind f)
                   (monad/bind g))
          right (monad/bind monad-one (fn [x] (monad/bind (f x) g)))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 5
              :errors []
              :logs []}
             monad-one))
      (is (= left right))
      (is (= {:id (:id left)
              :meta {}
              :value 45
              :errors []
              :logs []}
             left)
          "associativity law: order of bind operations doesn't affect value")))

  (testing "associativity with logs and errors"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "step"}
          monad-one (monad/pure "ok")
          f (fn [s] (monad/pure (str s "1") :logs [l]))
          g (fn [_] (bucket/grab nil :errors [{:message "boom"}]))
          left (-> monad-one
                   (monad/bind f)
                   (monad/bind g))
          right (monad/bind monad-one (fn [x] (monad/bind (f x) g)))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value "ok"
              :errors []
              :logs []}
             monad-one))
      (is (= left right))
      (is (= {:id (:id left)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "boom"}]
              :logs [l]}
             left)
          "associativity holds with logs and error handling"))))
