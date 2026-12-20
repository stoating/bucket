(ns bucket.core.strategy-test
  "Tests for bucket.core.strategy: checking and calling the combining functions."
  (:require [bucket.core.strategy :as strategy]
            [clojure.test :refer [deftest is]]))

(defn- entry [value]
  {:depth 0 :time 0 :level :info :value value})

(deftest combine-test
  (is (= {:a 1 :b 2} (strategy/combine merge {} [{:a 1} {:a 9 :b 2} {:a 1}])))
  (is (= {:a 1} (strategy/combine (fn [m & _] m) {} [{:a 1} {:b 2}])))
  (is (= [(entry 1) (entry 2)] (strategy/combine (:logs-fn strategy/defaults) [] [[(entry 1)] [(entry 1) (entry 2)]]))
      "the default keeps shared history once")
  (is (= [{:kind :reported} {:kind :thrown}] (strategy/combine concat [] [[{:kind :reported}] [] [{:kind :thrown}]])))
  (is (= {} (strategy/combine merge {} [])) "always the empty's kind")
  (is (= [] (strategy/combine (constantly nil) [] [[(entry 1)]]))))

(deftest combine-buckets-test
  (let [a {:id "a" :meta {:x 1} :value 1 :logs [(entry 1)] :errors []}
        b {:id "b" :meta {:x 2 :y 3} :value 2 :logs [(entry 2)] :errors [{:kind :reported}]}]
    (is (= {:meta {:x 2 :y 3}
            :logs [(assoc (entry 1) :bucket "a") (entry 2)]
            :errors [{:kind :reported}]}
           (strategy/combine-buckets {} "b" [a b]))
        "the defaults; the entries of the bucket own-id names stay untagged")
    (is (= {:x 1} (:meta (strategy/combine-buckets {:meta-fn (fn [m & _] m) :name "kept apart"} nil [a b])))
        "a strategy given; other options left alone")
    (is (= [(assoc (entry 1) :bucket "a")] (:logs (strategy/combine-buckets {:logs-fn nil} nil [a])))
        "nil is the default")))
