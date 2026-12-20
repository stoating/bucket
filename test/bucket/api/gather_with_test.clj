(ns bucket.api.gather-with-test
  "Bucket/gather-with - call a step on each item, then gather the results."
  (:require [bucket :as bucket]
            [bucket.monad :as bucket-monad]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]
            [monad])
  (:import [java.time Instant]))

(deftest gather-with-success
  (testing "double numbers"
    (let [result (bucket/gather-with (fn [x] (bucket/grab (* x 2))) [1 2 3 4 5])]
      (is (= {:id (:id result) :meta {} :value [2 4 6 8 10] :errors [] :logs []} result))))

  (testing "logs from each call are gathered, tagged with the call's bucket"
    (let [log-for (fn [s] {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :debug :value (str "Do " s)})
          result (bucket/gather-with (fn [s] (bucket/grab (str s "!") :logs [(log-for s)])) ["a" "b"])]
      (is (= ["a!" "b!"] (:value result)))
      (is (= ["Do a" "Do b"] (map :value (:logs result))))
      (is (every? string? (map :bucket (:logs result))))
      (is (apply not= (map :bucket (:logs result)))))))

(deftest gather-with-errors
  (testing "every failing item contributes its errors"
    (let [ensure-positive (fn [n] (if (pos? n)
                                    (bucket/grab n)
                                    (bucket/grab nil :errors [(str n " must be positive")])))
          result (bucket/gather-with ensure-positive [1 0 3 -1])]
      (is (bucket/failed? result))
      (is (= ["0 must be positive" "-1 must be positive"] (map :message (:errors result))))))

  (testing "a step that throws or forgets to grab fails only that item"
    (let [step (fn [x] (case x 1 (bucket/grab :ok) 2 (throw (ex-info "kaboom" {})) 3 :plain))
          result (bucket/gather-with step [1 2 3])]
      (is (= [:ok nil nil] (:value result)))
      (is (= "kaboom" (:message (first (:errors result)))))
      (is (re-find #"must return a bucket" (:message (second (:errors result))))))))

(deftest gather-with-options
  (testing "meta is merged by default; :meta-fn combines it otherwise"
    (let [step (fn [x] (bucket/grab (* x 2) :meta {:last-input x}))]
      (is (= {:last-input 3} (:meta (bucket/gather-with step [1 2 3]))))
      (is (= {:last-input 1} (:meta (bucket/gather-with step [1 2 3] :meta-fn (fn [m & _] m)))))))
  (testing "unknown options throw"
    (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (bucket/gather-with bucket/grab [1] :log :none)))))))

(defn- even-only
  "A step that records each item it sees in `seen` and fails on odd ones."
  [seen x]
  (swap! seen conj x)
  (if (odd? x)
    (bucket/grab nil :errors [(str x " is odd")])
    (bucket/grab x)))

(deftest gather-with-fail-fast
  (testing "the step isn't called after the first failure, whose errors are the result's"
    (let [seen (atom [])
          result (bucket/gather-with (partial even-only seen) [2 3 4 5] :fail-fast? true)]
      (is (= [2 3] @seen))
      (is (= ["3 is odd"] (map :message (:errors result))))
      (is (nil? (:value result)))))
  (testing "without a failure, the same value as the default"
    (is (= [2 4] (:value (bucket/gather-with (partial even-only (atom [])) [2 4] :fail-fast? true)))))
  (testing "the same result as the generic monad/map-m, apart from the id"
    (let [generic (monad/map-m bucket-monad/instance (partial even-only (atom [])) [2 3 4])
          fail-fast (bucket/gather-with (partial even-only (atom [])) [2 3 4] :fail-fast? true)]
      (is (= (dissoc generic :id) (dissoc fail-fast :id)))))
  (testing "can't be combined with :logs-fn, :meta-fn or :errors-fn"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be combined with :errors"
                          (bucket/gather-with bucket/grab [1] :fail-fast? true :errors-fn concat)))))
