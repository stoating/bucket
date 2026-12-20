(ns bucket.wrap.wrap-nesting-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.wrap :as wrap]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed-logs]]))

(defn boom [& _] (throw (ex-info "explode" {:code 500})))

(defn values+depths
  "The depth and printed message of each of the bucket's log entries."
  [resp]
  (mapv (juxt :depth :value) (printed-logs resp)))

(defn inner [x]
  (println "inner printing" x)
  (bucket/grab (* 3 x) :logs (log/log [] "inner log")))

(defn middle [x]
  (bucket/pass (wrap/wrap inner (bucket/grab (inc x)))
               (fn [v] (bucket/grab {:middle v}))))

(defn outer [x]
  (bucket/pass (wrap/wrap middle (bucket/grab (* 2 x)))
               (fn [v] (bucket/grab {:outer v}))))

(deftest wrap-nested-calls-depth
  (testing "wrapped calls made inside a wrapped fn nest beneath it"
    (let [resp (-> (wrap/wrap outer (bucket/grab 5))
                   (update :logs log/log "after"))]
      (is (= {:outer {:middle 33}} (:value resp)))
      (is (= [[0 "--> bucket.wrap.wrap-nesting-test/outer"]
              [1 "args: [5]"]
              [1 "--> bucket.wrap.wrap-nesting-test/middle"]
              [2 "args: [10]"]
              [2 "--> bucket.wrap.wrap-nesting-test/inner"]
              [3 "args: [11]"]
              [3 "inner printing 11"]
              [3 "inner log"]
              [3 "returning: 33"]
              [2 "<-- bucket.wrap.wrap-nesting-test/inner (bucket.wrap.wrap-nesting-test/middle)"]
              [2 "returning: {:middle 33}"]
              [1 "<-- bucket.wrap.wrap-nesting-test/middle (bucket.wrap.wrap-nesting-test/outer)"]
              [1 "returning: {:outer {:middle 33}}"]
              [0 "<-- bucket.wrap.wrap-nesting-test/outer"]
              [0 "after"]]
             (values+depths resp))))))

(deftest wrap-nested-error-short-circuits-outer
  (testing "an inner failure surfaces as the outer result's error"
    (let [f (fn [x] (bucket/pass (wrap/wrap boom (bucket/grab x))
                                 (fn [_] (bucket/grab :unreachable))))
          resp (wrap/wrap f (bucket/grab 1))]
      (is (nil? (:value resp)))
      (is (= ["explode"] (map :message (:errors resp)))))))
