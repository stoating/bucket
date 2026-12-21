(ns bucket.core.strategy-test
  "Tests of bucket.core.strategy, combining the :meta, :logs and :errors of
   several buckets: the standard calls first, then the edge cases."
  (:require [bucket.core.strategy :as strategy]
            [clojure.test :refer [deftest is testing]]))

(defn- entry [value]
  {:depth 0 :time 0 :level :info :value value})

(deftest defaults
  (testing "standard: merge, bucket.log's combine, concat"
    (is (= #{:meta-fn :logs-fn :errors-fn} (set (keys strategy/defaults))))
    (is (= merge (:meta-fn strategy/defaults)))
    (is (= concat (:errors-fn strategy/defaults)))))

(deftest combine
  (testing "standard: metas merged, later ones win"
    (is (= {:a 1 :b 2} (strategy/combine merge {} [{:a 1} {:a 9 :b 2} {:a 1}]))))
  (testing "standard: a strategy keeping the first"
    (is (= {:a 1} (strategy/combine (fn [m & _] m) {} [{:a 1} {:b 2}]))))
  (testing "standard: the default logs strategy keeps shared history once"
    (is (= [(entry 1) (entry 2)] (strategy/combine (:logs-fn strategy/defaults) [] [[(entry 1)] [(entry 1) (entry 2)]]))))
  (testing "standard: errors concatenated"
    (is (= [{:kind :reported} {:kind :thrown}] (strategy/combine concat [] [[{:kind :reported}] [] [{:kind :thrown}]]))))
  (testing "edge: always the empty's kind, also with no parts or a nil result"
    (is (= {} (strategy/combine merge {} [])))
    (is (= [] (strategy/combine (constantly nil) [] [[(entry 1)]])))
    (is (vector? (strategy/combine concat [] [[1] [2]])) "concat's lazy seq becomes a vector")))

(deftest combine-buckets
  (let [a {:id "a" :meta {:x 1} :value 1 :logs [(entry 1)] :errors []}
        b {:id "b" :meta {:x 2 :y 3} :value 2 :logs [(entry 2)] :errors [{:kind :reported}]}]
    (testing "standard: the defaults; the entries of the bucket own-id names stay untagged"
      (is (= {:meta {:x 2 :y 3}
              :logs [(assoc (entry 1) :bucket "a") (entry 2)]
              :errors [{:kind :reported}]}
             (strategy/combine-buckets {} "b" [a b]))))
    (testing "standard: a strategy given; other keys of the map are ignored"
      (is (= {:x 1} (:meta (strategy/combine-buckets {:meta-fn (fn [m & _] m) :name "kept apart"} nil [a b])))))
    (testing "edge: nil is the default"
      (is (= [(assoc (entry 1) :bucket "a")] (:logs (strategy/combine-buckets {:logs-fn nil} nil [a]))))
      (is (= {:x 1} (:meta (strategy/combine-buckets nil nil [a])))))
    (testing "edge: no buckets combine into empty ones"
      (is (= {:meta {} :logs [] :errors []} (strategy/combine-buckets {} nil []))))))
