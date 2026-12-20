(ns bucket.api.gather-test
  "Bucket/gather - combine Buckets into a new Bucket of their values."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]])
  (:import [java.time Instant]))

(defn- at [s] (Instant/parse s))

(def l1 {:depth 0 :time (at "2024-01-15T10:30:00Z") :level :info :value "A"})
(def l2 {:depth 0 :time (at "2024-01-15T10:30:01Z") :level :info :value "B"})

(deftest gather-success-cases
  (testing "values are collected into a new bucket"
    (let [bs [(bucket/grab 1) (bucket/grab 2) (bucket/grab 3)]
          result (bucket/gather bs)]
      (is (not-any? #{(:id result)} (map :id bs)) "gather makes a new bucket")
      (is (= {:id (:id result) :meta {} :value [1 2 3] :errors [] :logs []} result))))

  (testing "logs keep their order and record their bucket of origin"
    (let [b1 (bucket/grab "x" :logs [l1])
          b2 (bucket/grab "y" :logs [l2])
          result (bucket/gather [b1 b2])]
      (is (= ["x" "y"] (:value result)))
      (is (= [(assoc l1 :bucket (:id b1)) (assoc l2 :bucket (:id b2))] (:logs result)))))

  (testing "a name is not invented"
    (is (not (contains? (bucket/gather [(bucket/grab 1 :name "a")]) :name))))

  (testing "empty input"
    (is (= [] (:value (bucket/gather []))))))

(deftest gather-errors
  (testing "by default every input's errors are collected, tagged with their origin"
    (let [ok (bucket/grab 1 :logs [l1])
          e1 (bucket/grab nil :errors [{:message "boom"}])
          e2 (bucket/grab nil :errors [(RuntimeException. "bad") "ctx"])
          result (bucket/gather [ok e1 e2])]
      (is (bucket/failed? result))
      (is (= [["boom" (:id e1)] ["bad" (:id e2)] ["ctx" (:id e2)]]
             (map (juxt :message :bucket) (:errors result))))
      (is (= [1 nil nil] (:value result)) "values of the inputs are still collected")
      (is (= [(assoc l1 :bucket (:id ok))] (:logs result)) "logs of all inputs are kept")))

  (testing "an :errors-fn can keep only the first failing bucket's errors"
    (let [result (bucket/gather [(bucket/grab 1)
                                 (bucket/grab nil :errors ["first" "first-b"])
                                 (bucket/grab nil :errors [{:message "second"}])]
                                :errors-fn (fn [& es] (first (filter seq es))))]
      (is (= ["first" "first-b"] (map :message (:errors result))))))

  (testing ":errors-fn as a function"
    (let [result (bucket/gather [(bucket/grab nil :errors [{:message "a"}]) (bucket/grab nil :errors [{:message "b"}])]
                                :errors-fn (fn [& error-vecs] (take 1 (apply concat error-vecs))))]
      (is (= ["a"] (map :message (:errors result)))))))

(deftest gather-meta
  (testing "meta is merged by default, later buckets win"
    (let [result (bucket/gather [(bucket/grab 1 :meta {:source :db :stage 1})
                                 (bucket/grab 2 :meta {:validated true :stage 2})])]
      (is (= {:source :db :validated true :stage 2} (:meta result)))))

  (testing ":meta-fn gets the metas in order"
    (let [bs [(bucket/grab 1 :meta {:a 1}) (bucket/grab 2 :meta {:b 2}) (bucket/grab 3 :meta {:c 3})]]
      (is (= {:a 1} (:meta (bucket/gather bs :meta-fn (fn [m & _] m)))))
      (is (= {:c 3} (:meta (bucket/gather bs :meta-fn (fn [& ms] (last ms))))))
      (is (= {} (:meta (bucket/gather bs :meta-fn (fn [& _] nil)))) "nil gives {}")
      (is (= {:count 3} (:meta (bucket/gather bs :meta-fn (fn [& metas] {:count (count metas)})))))
      (is (= {} (:meta (bucket/gather []))) "no buckets, no meta"))))

(deftest gather-logs
  (let [b1 (bucket/grab 1 :logs [l2])
        b2 (bucket/grab 2 :logs [l1])
        tagged (fn [l b] (assoc l :bucket (:id b)))]
    (testing ":gather (default) keeps bucket order"
      (is (= [(tagged l2 b1) (tagged l1 b2)] (:logs (bucket/gather [b1 b2])))))
    (testing ":chronological sorts by time"
      (is (= [(tagged l1 b2) (tagged l2 b1)] (:logs (bucket/gather [b1 b2] :logs-fn log/chronological)))))
    (testing ":take-first / :take-last / :drop"
      (is (= [(tagged l2 b1)] (:logs (bucket/gather [b1 b2] :logs-fn (fn [l & _] l)))))
      (is (= [(tagged l1 b2)] (:logs (bucket/gather [b1 b2] :logs-fn (fn [& ls] (last ls))))))
      (is (= [] (:logs (bucket/gather [b1 b2] :logs-fn (constantly nil))))))
    (testing "a function receives the tagged log vectors"
      (is (= 2 (count (:logs (bucket/gather [b1 b2] :logs-fn concat))))))))

(deftest gather-shared-history
  (testing "history shared by derived buckets is kept once"
    (let [base (bucket/grab 10 :logs (log/log [] "start"))
          result (bucket/gather [(bucket/stir-in base inc) (bucket/stir-in base dec)])]
      (is (= [11 9] (:value result)))
      (is (= ["start"] (map :value (:logs result)))))))

(deftest gather-rejects-bad-input
  (testing "unknown options and strategies throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :meta-fn"
                          (misusing (fn [] (bucket/gather [] :meta-fun merge)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":logs-fn must be a function of the log vectors, got :sorted"
                          (misusing (fn [] (bucket/gather [] :logs-fn :sorted))))))
  (testing "non-bucket inputs throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"argument 2 is not a bucket"
                          (misusing (fn [] (bucket/gather [(bucket/grab 1) 2])))))))

(deftest gather-fail-fast
  (testing "stops at the first failed bucket: its errors, the logs before it, no value"
    (let [result (bucket/gather [(bucket/grab 1 :logs (log/log [] "one"))
                                 (bucket/grab nil :errors ["two failed"])
                                 (bucket/grab nil :errors ["three failed"])]
                                :fail-fast? true)]
      (is (= ["two failed"] (map :message (:errors result))))
      (is (= ["one"] (map :value (:logs result))))
      (is (nil? (:value result)))))
  (testing "without a failure, the vector of values"
    (is (= [1 2] (:value (bucket/gather [(bucket/grab 1) (bucket/grab 2)] :fail-fast? true)))))
  (testing "a non-bucket input still throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: argument 1 is not a bucket"
                          (misusing (fn [] (bucket/gather [1] :fail-fast? true)))))))
