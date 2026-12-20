(ns bucket.core.options-test
  "Helpers in bucket.core.options."
  (:require [bucket.core.options :as options]
            [clojure.test :refer [deftest is testing]]))

(deftest check-steps!
  (testing "functions pass"
    (is (nil? (options/check-steps! "brigade" [inc (fn [x] x) :k]))))
  (testing "a non-function names its position and type"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"brigade: step 2 is not a function \(java.lang.Long\)"
                          (options/check-steps! "brigade" [inc 42])))))

(deftest check-booleans!
  (testing "true, false and absent options pass"
    (is (nil? (options/check-booleans! "gather" [:fail-fast?] {:fail-fast? true})))
    (is (nil? (options/check-booleans! "gather" [:fail-fast?] {}))))
  (testing "anything else throws, naming the option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :fail-fast\? must be true or false, got :yes"
                          (options/check-booleans! "gather" [:fail-fast?] {:fail-fast? :yes})))))

(deftest fail-fast-conflict-message
  (is (= (str "gather: :fail-fast? true stops at the first failure like the plain monad, "
              "so it can't be combined with :logs, :meta")
         (@#'options/fail-fast-conflict-message "gather" [:logs :meta]))))

(deftest check-fail-fast!
  (testing ":fail-fast? alone, or false with other options, passes"
    (is (nil? (options/check-fail-fast! "gather" {:fail-fast? true} [:logs :meta])))
    (is (nil? (options/check-fail-fast! "gather" {:fail-fast? false :logs :drop} [:logs :meta]))))
  (testing "true with an excluded option throws, naming the options but not their values"
    (let [e (try (options/check-fail-fast! "gather" {:fail-fast? true :meta :take-first :logs :drop} [:logs :meta])
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= "gather: :fail-fast? true stops at the first failure like the plain monad, so it can't be combined with :logs, :meta"
             (ex-message e)))
      (is (= [:logs :meta] (:options (ex-data e)))))))

(deftest check-throw-if!
  (is (= any? (options/check-throw-if! "op" any?)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"op: :throw-if must be a function" (options/check-throw-if! "op" :fatal?))))
