(ns bucket.core.strategy-test
  "Tests for bucket.core.strategy: checking and calling the combining functions."
  (:require [bucket.core.strategy :as strategy]
            [clojure.test :refer [deftest is]]))

(deftest check-fn!-test
  (is (= merge (strategy/check-fn! :meta-fn "f" merge)))
  (is (= #'concat (strategy/check-fn! :errors-fn "f" #'concat)) "a var is a function")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :meta-fn must be a function of the metas, got :merge"
                        (strategy/check-fn! :meta-fn "f" :merge)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :logs-fn must be a function of the log vectors, got :concat"
                        (strategy/check-fn! :logs-fn "f" :concat))))

(deftest combine-meta-test
  (is (= {:a 1 :b 2} (strategy/combine-meta merge [{:a 1} {:a 9 :b 2} {:a 1}])))
  (is (= {:a 1} (strategy/combine-meta (fn [m & _] m) [{:a 1} {:b 2}])))
  (is (= {} (strategy/combine-meta merge [])) "always a map"))

(deftest combine-logs-test
  (is (= [{:value 1} {:value 2}] (strategy/combine-logs (:logs-fn strategy/defaults) [[{:value 1}] [{:value 1} {:value 2}]]))
      "the default keeps shared history once")
  (is (= [] (strategy/combine-logs (constantly nil) [[{:value 1}]])) "always a vector"))

(deftest combine-errors-test
  (is (= [{:kind :reported} {:kind :thrown}] (strategy/combine-errors concat [[{:kind :reported}] [] [{:kind :thrown}]])))
  (is (= [] (strategy/combine-errors (fn [& _] nil) [[{:kind :reported}]])) "always a vector"))
