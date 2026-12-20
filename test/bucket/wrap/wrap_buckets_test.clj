(ns bucket.wrap.wrap-buckets-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed printed-logs]])
  (:import [java.time Instant]))

(defn add [x y] (+ x y))

(defn values+depths
  "The depth and printed message of each of the bucket's log entries."
  [resp]
  (mapv (juxt :depth :value) (printed-logs resp)))

(deftest wrap-keeps-first-bucket-identity
  (testing "result keeps the first argument's :id/:name and merges :meta"
    (let [b1 (bucket/grab 1 :name "first" :meta {:a 1 :shared :b1})
          b2 (bucket/grab 2 :meta {:b 2 :shared :b2})
          resp (wrap/wrap add b1 b2)]
      (is (= (:id b1) (:id resp)))
      (is (= "first" (:name resp)))
      (is (= {:a 1 :b 2 :shared :b2} (:meta resp))))))

(deftest wrap-accumulates-input-logs
  (testing "input logs come first, and nested depth continues from them"
    (let [l0 {:depth 2 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "before"}
          resp (wrap/wrap add (bucket/grab 1 :logs [l0]) (bucket/grab 2))]
      (is (= l0 (first (:logs resp))))
      (is (= [[2 "--> bucket.wrap.wrap-buckets-test/add"]
              [3 "args: [1 2]"]
              [3 "returning: 3"]
              [2 "<-- bucket.wrap.wrap-buckets-test/add"]]
             (rest (values+depths resp))))
      (is (= 2 (entry/next-depth (:logs resp))) "after the call, back at its depth"))))

(deftest wrap-dedupes-shared-log-prefix
  (testing "buckets derived from one another don't duplicate shared logs"
    (let [b1 (wrap/wrap add (bucket/grab 1) (bucket/grab 1))
          b2 (bucket/pass b1 (fn [x] (wrap/wrap add (bucket/grab x) (bucket/grab 10))))
          resp (wrap/wrap add b1 b2)]
      (is (= 14 (:value resp)))
      (is (= ["args: [1 1]" "args: [2 10]" "args: [2 12]"]
             (filter (fn [x] (str/starts-with? x "args")) (printed resp))))
      (is (= [0 1 1 0 0 1 1 0 0 1 1 0] (map :depth (:logs resp)))
          "sequential calls stay at the same level"))))

(deftest wrap-merges-returned-bucket
  (testing "f may return a Bucket; its value, logs and meta are merged"
    (let [f (fn [x y] (bucket/grab (* x y) :meta {:op :mul} :logs (log/log [] "multiplying")))
          resp (wrap/wrap f (bucket/grab 3 :meta {:src :in}) (bucket/grab 4))]
      (is (= 12 (:value resp)))
      (is (= {:src :in :op :mul} (:meta resp)))
      (is (= [1 "multiplying"] (nth (values+depths resp) 2))
          "logs written inside f start at the trace depth"))))

(deftest wrap-meta-strategy
  (testing ":meta controls how argument and returned meta combine"
    (let [b1 (bucket/grab 1 :meta {:a 1})
          b2 (bucket/grab 2 :meta {:b 2})
          f (fn [x y] (bucket/grab (+ x y) :meta {:c 3}))]
      (is (= {:a 1 :b 2 :c 3} (:meta (wrap/wrap f b1 b2))))
      (is (= {:a 1} (:meta (wrap/wrap {:meta-fn (fn [m & _] m)} f b1 b2)))))))
