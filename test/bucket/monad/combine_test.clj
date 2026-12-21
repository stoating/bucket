(ns bucket.monad.combine-test
  "Tests of bucket.monad.combine, many buckets into one, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.monad.combine :as combine]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(deftest combine
  (let [a (bucket/grab 1 :logs (log/log [] "a") :meta {:x 1})
        b (bucket/grab 2 :errors ["bad"] :meta {:y 2})
        g (combine/combine "gather" [a b] {})]
    (testing "standard: a new bucket of the values, entries tagged with their bucket"
      (is (= [1 2] (:value g)))
      (is (not= (:id a) (:id g)))
      (is (= [(:id a)] (map :bucket (:logs g))))
      (is (= [(:id b)] (map :bucket (:errors g)))))
    (testing "standard: metas merged"
      (is (= {:x 1 :y 2} (:meta g))))
    (testing "edge: no buckets"
      (is (= [] (:value (combine/combine "gather" [] {})))))
    (testing "edge: a non-bucket throws"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather" (misusing (fn [] (combine/combine "gather" [a 2] {}))))))))

(deftest grab-args
  (testing "standard: the arguments grab-if accepts grabbed, the rest as given"
    (let [b (bucket/grab 1)
          [x y] (combine/grab-args "wrap" (complement type/bucket?) [2 b])]
      (is (= 2 (:value x)))
      (is (identical? b y))))
  (testing "edge: none"
    (is (= [] (combine/grab-args "wrap" any? [])))))

(deftest combine-args
  (let [a (bucket/grab 1 :name "first")
        b (bucket/grab 2)]
    (testing "standard: continues the first bucket: its id and name"
      (let [call (combine/combine-args "wrap" [a b] {})]
        (is (= [(:id a) "first" [1 2]] ((juxt :id :name :value) call)))))
    (testing "edge: a failed argument: nil value, the call won't happen"
      (is (nil? (:value (combine/combine-args "wrap" [a (bucket/grab nil :errors ["x"])] {})))))
    (testing "edge: no arguments: an empty call"
      (is (= [] (:value (combine/combine-args "wrap" [] {})))))
    (testing "edge: a plain value says to pass a :grab-if"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"grab-if" (combine/combine-args "wrap" [a 2] {}))))))

(deftest apply-to-values
  (let [apply-to-values @#'combine/apply-to-values
        call (type/make "t" {:value [1 2] :logs [] :errors [] :meta {}})]
    (testing "standard: a plain value becomes :value"
      (is (= 3 (:value (apply-to-values + call merge)))))
    (testing "edge: a returned bucket is continued with"
      (is (= :x (:value (apply-to-values (fn [_ _] (bucket/grab :x)) call merge)))))))

(deftest invoke
  (let [call (combine/combine-args "bucketize" [(bucket/grab 1) (bucket/grab 2)] {})]
    (testing "standard: f on the values"
      (is (= 3 (:value (combine/invoke + call {})))))
    (testing "edge: a failed call is skipped, with a skip log"
      (let [failed (combine/combine-args "bucketize" [(bucket/grab nil :errors ["x"])] {})
            r (combine/invoke inc failed {})]
        (is (type/failed? r))
        (is (= 1 (count (:logs r))))))
    (testing "edge: an exception becomes an error; :catch? false lets it through"
      (is (type/failed? (combine/invoke (fn [_ _] (throw (ex-info "boom" {}))) call {})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (combine/invoke (fn [_ _] (throw (ex-info "boom" {}))) call {:catch? false}))))))
