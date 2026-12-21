(ns bucket.core.options-test
  "Tests of bucket.core.options, the checks every operation runs on its
   arguments, one deftest per function: the standard calls first, then the
   edge cases."
  (:require [bucket :as bucket]
            [bucket.core.options :as options]
            [clojure.test :refer [deftest is testing]]))

(defn- own-check
  "An option check that always throws, naming the op and the value."
  [op v]
  (throw (ex-info (str op ": own check of " v) {})))

(deftest check-if!
  (testing "standard: a function passes and is returned"
    (is (= nil? (options/check-if! :grab-if "grab" nil?))))
  (testing "standard: anything else throws, saying what the predicate is called with"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"grab: :grab-if must be a function of an argument, such as nil\?, got clojure.lang.Keyword"
                          (options/check-if! :grab-if "grab" :nil?)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"recover: :recover-if must be a function of one error entry, such as bucket.error/reported\?"
                          (options/check-if! :recover-if "recover" "reported?"))))
  (testing "edge: a var passes too"
    (is (= #'nil? (options/check-if! :grab-if "grab" #'nil?))))
  (testing "edge: a keyword is refused, though it is callable: (:fatal? e) on an exception is always nil"
    (is (thrown? clojure.lang.ExceptionInfo (options/check-if! :throw-if "wrap" :fatal?)))))

(deftest check-throw-if!
  (testing "standard: a function passes and is returned"
    (is (= any? (options/check-throw-if! "op" any?))))
  (testing "edge: a keyword throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"op: :throw-if must be a function of the exception, such as any\?"
                          (options/check-throw-if! "op" :fatal?)))))

(deftest check-fn-name!
  (testing "standard: a non-blank string passes and is returned"
    (is (= "my-step" (options/check-fn-name! "wrap" "my-step"))))
  (testing "edge: blank or not a string throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: :fn-name must be a non-blank string, got java.lang.String"
                          (options/check-fn-name! "wrap" "  ")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: :fn-name must be a non-blank string, got :x"
                          (options/check-fn-name! "wrap" :x)))
    (is (thrown? clojure.lang.ExceptionInfo (options/check-fn-name! "wrap" nil)))))

(deftest check-boolean!
  (let [check (@#'options/check-boolean! :fail-fast?)]
    (testing "standard: true and false pass"
      (is (nil? (check "gather" true)))
      (is (nil? (check "gather" false))))
    (testing "edge: a truthy non-boolean and nil throw"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :fail-fast\? must be true or false, got 1"
                            (check "gather" 1)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :fail-fast\? must be true or false, got nil"
                            (check "gather" nil))))))

(deftest check-fn-of!
  (testing "standard: a function passes and is returned"
    (is (= merge ((@#'options/check-fn-of! :meta-fn "the metas" false) "gather" merge))))
  (testing "standard: anything else throws, saying what it is called with"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: :record-fn must be a function of one entry, got 3"
                          ((@#'options/check-fn-of! :record-fn "one entry" true) "wrap" 3))))
  (testing "edge: nil passes only when allowed"
    (is (nil? ((@#'options/check-fn-of! :record-fn "one entry" true) "wrap" nil)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :meta-fn must be a function of the metas, got nil"
                          ((@#'options/check-fn-of! :meta-fn "the metas" false) "gather" nil)))))

(deftest check-options!
  (testing "standard: allowed, valid options pass and are returned"
    (is (= {:meta-fn merge :fail-fast? false}
           (options/check-options! "gather" #{:meta-fn :fail-fast?} {:meta-fn merge :fail-fast? false}))))
  (testing "standard: an unknown option throws with a suggestion"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"op: unknown option :b \(:b -> did you mean :a\?\). Allowed: :a, :meta-fn"
                          (options/check-options! "op" #{:a :meta-fn} {:a 1 :b 3}))))
  (testing "standard: a shared option is checked by its entry in the table"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"op: :meta-fn must be a function of the metas, got 3"
                          (options/check-options! "op" #{:meta-fn} {:meta-fn 3}))))
  (testing "edge: an option with no check is only checked for being allowed"
    (is (= {:a 1} (options/check-options! "op" #{:a} {:a 1}))))
  (testing "edge: the op's own checks go over the shared ones"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"op: own check of 1"
                          (options/check-options! "op" #{:a} {:a 1} {:a own-check})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"op: own check of 3"
                          (options/check-options! "op" #{:meta-fn} {:meta-fn 3} {:meta-fn own-check}))))
  (testing "edge: options are checked in key order, so the first error is always the same"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":fail-fast\?"
                          (options/check-options! "op" #{:fail-fast? :meta-fn} {:meta-fn 3 :fail-fast? 3}))))
  (testing "edge: no options"
    (is (nil? (options/check-options! "op" #{:a} nil)))))

(deftest fail-fast-conflict-message
  (testing "standard: names the conflicting options"
    (is (= (str "gather: :fail-fast? true stops at the first failure like the plain monad, "
                "so it can't be combined with :logs-fn, :meta-fn")
           (@#'options/fail-fast-conflict-message "gather" [:logs-fn :meta-fn])))))

(deftest check-fail-fast!
  (testing "standard: :fail-fast? alone, or false with other options, passes"
    (is (nil? (options/check-fail-fast! "gather" {:fail-fast? true} [:logs-fn :meta-fn])))
    (is (nil? (options/check-fail-fast! "gather" {:fail-fast? false :logs-fn concat} [:logs-fn :meta-fn]))))
  (testing "standard: true with an excluded option throws, naming the options (sorted) but not their values"
    (let [e (try (options/check-fail-fast! "gather" {:fail-fast? true :meta-fn merge :logs-fn concat} [:meta-fn :logs-fn])
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= "gather: :fail-fast? true stops at the first failure like the plain monad, so it can't be combined with :logs-fn, :meta-fn"
             (ex-message e)))
      (is (= [:logs-fn :meta-fn] (:options (ex-data e))))))
  (testing "edge: an excluded option given as nil still conflicts: it is the key that counts"
    (is (thrown? clojure.lang.ExceptionInfo
                 (options/check-fail-fast! "gather" {:fail-fast? true :logs-fn nil} [:logs-fn])))))

(deftest check-combine-opts!
  (testing "standard: the strategies, or :fail-fast? alone, pass and are returned"
    (is (= {:meta-fn merge} (options/check-combine-opts! "gather" {:meta-fn merge})))
    (is (= {:fail-fast? true} (options/check-combine-opts! "gather" {:fail-fast? true}))))
  (testing "edge: :fail-fast? true with a strategy throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: .* can't be combined with :errors-fn"
                          (options/check-combine-opts! "gather" {:fail-fast? true :errors-fn concat}))))
  (testing "edge: an option of another operation is unknown here"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: unknown option :name"
                          (options/check-combine-opts! "gather" {:name "x"})))))

(deftest check-buckets!
  (testing "standard: buckets pass"
    (is (nil? (options/check-buckets! "gather" [(bucket/grab 1) (bucket/grab 2)]))))
  (testing "standard: a non-bucket names its position (from 1) and type"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"gather: argument 2 is not a bucket \(java.lang.Long\); wrap plain values with \(bucket/grab x\)$"
                          (options/check-buckets! "gather" [(bucket/grab 1) 2]))))
  (testing "edge: the hint ends the message"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"\(bucket/grab x\), or so$"
                          (options/check-buckets! "gather" [2] "or so"))))
  (testing "edge: none passes"
    (is (nil? (options/check-buckets! "gather" [])))))

(deftest check-steps!
  (testing "standard: functions pass, keywords and other callables too"
    (is (nil? (options/check-steps! "brigade" [inc (fn [x] x) :k]))))
  (testing "standard: a non-function names its position and type"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"brigade: step 2 is not a function \(java.lang.Long\)"
                          (options/check-steps! "brigade" [inc 42]))))
  (testing "edge: none passes"
    (is (nil? (options/check-steps! "brigade" [])))))
