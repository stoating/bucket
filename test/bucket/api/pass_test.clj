(ns bucket.api.pass-test
  (:require [bucket :as bucket]
            [bucket.core.step]
            [bucket.error :as error]
            [bucket.log :as log]
            [clojure.test :refer [deftest is testing]])
  (:import [java.time Instant]))

(deftest pass-basic
  (let [bucket-one (bucket/grab 5)
        result (bucket/pass bucket-one (fn [x] (bucket/grab (* x 2))))]
    (is (= {:id (:id bucket-one)
            :meta {}
            :value 5
            :errors []
            :logs []}
           bucket-one))
    (is (= {:id (:id bucket-one)
            :meta {}
            :value 10
            :errors []
            :logs []}
           result)))

  (let [bucket-one (bucket/grab "hello")
        append-world (fn [s] (bucket/grab (str s " world")))
        to-upper (fn [s] (bucket/grab (.toUpperCase s)))
        result (-> bucket-one
                   (bucket/pass append-world)
                   (bucket/pass to-upper))]
    (is (= {:id (:id bucket-one)
            :meta {}
            :value "hello"
            :errors []
            :logs []}
           bucket-one))
    (is (= {:id (:id bucket-one)
            :meta {}
            :value "HELLO WORLD"
            :errors []
            :logs []}
           result))))

(deftest pass-logs
  (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Step1"}
        l2 {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "Step2"}
        bucket-one (bucket/grab 1 :logs [l1])
        inc-with-log (fn [n] (bucket/grab (inc n) :logs [l2]))
        result (-> bucket-one
                   (bucket/pass inc-with-log))]
    (is (= {:id (:id bucket-one)
            :meta {}
            :value 1
            :errors []
            :logs [l1]}
           bucket-one))
    (is (= {:id (:id bucket-one)
            :meta {}
            :value 2
            :errors []
            :logs [l1 l2]}
           result))))

(defn- never-called [_] (bucket/grab :never))

(deftest pass-errors
  (let [ex (ex-info "Invalid" {})
        err (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "ctx"}])
        res (bucket/pass err never-called)]
    (is (= err (assoc res :logs [])))
    (is (= [[:warning "skipped pass bucket.api.pass-test/never-called: the bucket has 2 errors"]]
           (map (juxt :level :value) (:logs res))))
    (is (= err (bucket/pass err never-called :log-skip? false)))))

(deftest pass-metadata-behavior
  (testing "metadata preserved when only input bucket has metadata"
    (let [bucket-one (bucket/grab 5 :meta {:source :db :query-id 123})
          result (bucket/pass bucket-one (fn [x] (bucket/grab (* x 2))))]
      (is (= {:source :db :query-id 123}
             (:meta bucket-one))
          "original bucket should have metadata")
      (is (= {:source :db :query-id 123}
             (:meta result))
          "pass preserves input bucket metadata")))

  (testing "metadata from input bucket preserved even when function returns bucket with different metadata"
    (let [bucket-one (bucket/grab 10 :meta {:user "bob" :action "calculate"})
          with-meta-fn (fn [x] (bucket/grab (* x 2) :meta {:computed true :timestamp 9999}))
          result (bucket/pass bucket-one with-meta-fn)]
      (is (= {:user "bob" :action "calculate" :computed true :timestamp 9999}
             (:meta result))
          "by default pass merges the step's meta into the bucket's")
      (is (= {:user "bob" :action "calculate"}
             (:meta (bucket/pass bucket-one with-meta-fn :meta :take-first)))
          ":meta :take-first keeps the input bucket's meta")
      (is (= {:computed true :timestamp 9999}
             (:meta (bucket/pass bucket-one with-meta-fn :meta :take-last))))
      (is (= {:user "bob" :action "calculate"}
             (:meta (bucket/pass bucket-one with-meta-fn :meta [:take-if :user]))))
      (is (= {:keys 4}
             (:meta (bucket/pass bucket-one with-meta-fn :meta (fn [[a b]] {:keys (count (merge a b))})))))))

  (testing "metadata preserved through multiple passes"
    (let [bucket-one (bucket/grab 10 :meta {:session-id "xyz" :version 1})
          add-five (fn [x] (bucket/grab (+ x 5) :meta {:step :add}))
          times-two (fn [x] (bucket/grab (* x 2) :meta {:step :multiply}))
          result (-> bucket-one
                     (bucket/pass add-five)
                     (bucket/pass times-two))]
      (is (= {:session-id "xyz" :version 1 :step :multiply}
             (:meta result))
          "meta accumulates through the chain, later steps winning"))))

(deftest pass-graceful-failures
  (testing "a step returning a plain value fails the bucket with an explanation"
    (let [res (bucket/pass (bucket/grab 5 :name "job") (fn [x] (* x 2)))]
      (is (bucket/failed? res))
      (is (re-find #"must return a bucket.*java.lang.Long" (:message (first (:errors res)))))
      (is (= "job" (:name res)))))
  (testing "a step that throws fails the bucket with the exception"
    (let [res (bucket/pass (bucket/grab 5) (fn [_] (throw (ex-info "step blew up" {:k 1}))))]
      (is (= "step blew up" (:message (first (:errors res)))))
      (is (instance? clojure.lang.ExceptionInfo (:exception (first (:errors res)))))))
  (testing "a message-only error short-circuits"
    (let [ran (atom false)]
      (bucket/pass (bucket/grab nil :errors ["validation failed"]) (fn [_] (reset! ran true) (bucket/grab 1)))
      (is (false? @ran))))
  (testing "unknown options and bad strategies throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"pass: unknown option :mta"
                          (bucket/pass (bucket/grab 1) bucket/grab :mta :merge)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"invalid :meta :collect"
                          (bucket/pass (bucket/grab 1) bucket/grab :meta :collect)))))

(defn- twice [x] (bucket/grab (* 2 (or x 0)) :logs (log/log [] "doubled")))

(deftest pass-on-failure
  (let [warned (bucket/grab 5 :errors [{:message "stale cache" :recoverable? true}])
        broken (bucket/grab nil :errors [{:message "db down"}])]
    (testing ":skip (default) doesn't call the step"
      (is (= 5 (:value (bucket/pass warned twice :log-skip? false :on-failure :skip))))
      (is (= ["stale cache"] (map :message (:errors (bucket/pass warned twice))))))
    (testing ":continue runs the step on the current value, keeping the errors"
      (let [res (bucket/pass warned twice :on-failure :continue)]
        (is (= 10 (:value res)))
        (is (= ["stale cache"] (map :message (:errors res))))
        (is (= ["doubled"] (map :value (:logs res)))))
      (let [res (bucket/pass broken (fn [_] (bucket/grab nil :errors ["also failed"])) :on-failure :continue)]
        (is (= ["db down" "also failed"] (map :message (:errors res))) "the step's errors are added")))
    (testing "[:continue-if pred] continues only when (pred errors) is truthy"
      (let [ok? [:continue-if (fn [x] (every? :recoverable? x))]]
        (is (= 10 (:value (bucket/pass warned twice :on-failure ok?))))
        (let [res (bucket/pass broken twice :on-failure ok?)]
          (is (nil? (:value res)))
          (is (= ["skipped pass bucket.api.pass-test/twice: the bucket has 1 error"] (map :value (:logs res)))))))
    (testing "invalid strategies throw"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"invalid :on-failure :accept"
                            (bucket/pass warned twice :on-failure :accept)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":log-skip\? must be true or false"
                            (bucket/pass warned twice :log-skip? :no))))))

(deftest pass-skip-logging
  (testing "every skipped step leaves a :warning, unless turned off"
    (let [res (-> (bucket/grab nil :errors ["boom"])
                  (bucket/pass (fn [x] (bucket/grab x)))
                  (bucket/pass (fn [x] (bucket/grab x))))]
      (is (= [:warning :warning] (map :level (:logs res)))))
    (is (= [] (:logs (binding [bucket.core.step/*log-skips?* false]
                       (bucket/pass (bucket/grab nil :errors ["boom"]) bucket/grab)))))))

(deftest recover-test
  (let [failed (-> (bucket/grab 1 :name "job" :meta {:a 1})
                   (bucket/pass (fn [_] (bucket/grab nil :errors ["db down"]))))]
    (testing "a successful bucket is returned unchanged; f isn't called"
      (let [ok (bucket/grab 1)]
        (is (= ok (bucket/recover ok (fn [_] (throw (Exception. "never"))))))))
    (testing "a successful recovery clears the errors and logs what was recovered"
      (let [res (bucket/recover failed (fn [errors] (bucket/grab (count errors) :meta {:b 2})))]
        (is (= 1 (:value res)))
        (is (= [] (:errors res)))
        (is (= [(:id failed) "job" {:a 1 :b 2}] [(:id res) (:name res) (:meta res)]))
        (is (= "recovered from 1 error: db down" (:value (peek (:logs res)))))))
    (testing "processing continues after recovery"
      (is (= 42 (:value (-> failed
                            (bucket/pass (fn [x] (bucket/grab x)))
                            (bucket/recover (fn [_] (bucket/grab 41)))
                            (bucket/pass (fn [x] (bucket/grab (inc x)))))))))
    (testing "a failed recovery replaces the errors"
      (let [res (bucket/recover failed (fn [_] (bucket/grab nil :errors ["still down"])))]
        (is (= ["still down"] (map :message (:errors res))))))
    (testing "a throwing or non-bucket handler keeps the original errors and adds its own"
      (is (= ["db down" "handler broke"]
             (map :message (:errors (bucket/recover failed (fn [_] (throw (ex-info "handler broke" {}))))))))
      (is (re-find #"recover: the handler must return a bucket"
                   (:message (second (:errors (bucket/recover failed (fn [_] 7))))))))))

(deftest recover-when-test
  (let [reported (bucket/grab nil :errors ["no email"])
        thrown (bucket/pass (bucket/grab 1) (fn [_] (throw (ex-info "boom" {}))))
        both (bucket/gather [reported thrown])
        fallback (fn [_] (bucket/grab :guest))]
    (testing "the handler runs when :when accepts every error"
      (is (= :guest (:value (bucket/recover reported fallback :when error/reported?)))))
    (testing "an error :when rejects leaves the bucket unchanged, still failed"
      (is (= thrown (bucket/recover thrown fallback :when error/reported?)))
      (is (= both (bucket/recover both fallback :when error/reported?))))
    (testing "any predicate on one entry works"
      (is (= :guest (:value (bucket/recover thrown fallback
                                            :when (fn [error] (= "boom" (:message error))))))))
    (testing "a successful bucket is returned unchanged"
      (let [ok (bucket/grab 1)]
        (is (= ok (bucket/recover ok fallback :when error/reported?))))))
  (testing "a predicate that throws keeps the errors and adds its own"
    (is (= ["no email" "bad predicate"]
           (->> (bucket/recover (bucket/grab nil :errors ["no email"])
                                (fn [_] (bucket/grab 0))
                                :when (fn [_] (throw (ex-info "bad predicate" {}))))
                :errors
                (map :message)))))
  (testing ":when must be a function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"recover: :when must be a function of one error entry, such as bucket.error/reported\?, got clojure.lang.Keyword"
                          (bucket/recover (bucket/grab 1) bucket/grab :when :reported)))))
