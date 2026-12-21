(ns bucket.monad.check-test
  "Tests of bucket.monad.check, what bucket/check needs besides running,
   one deftest per var: the standard calls first, then the edge cases."
  (:require [bucket.monad.check :as check]
            [clojure.test :refer [deftest is testing]]))

(deftest options
  (testing "standard: check's options"
    (is (= #{:explain :message} check/options))))

(deftest option-checks
  (let [{:keys [explain message]} check/option-checks]
    (testing "standard: a function or keyword :explain, a string :message, pass"
      (is (some? (explain "check" str)))
      (is (nil? (explain "check" :reason)))
      (is (nil? (message "check" "too young"))))
    (testing "edge: anything else throws"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":explain must be a function" (explain "check" 1)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check: :message must be a string, got java.lang.Long" (message "check" 1))))))

(deftest predicate-name
  (let [predicate-name @#'check/predicate-name]
    (testing "standard: a function by its name, a keyword as written"
      (is (= "clojure.core/pos?" (predicate-name pos?)))
      (is (= ":email" (predicate-name :email))))
    (testing "edge: a set by what it is: its values may be secret"
      (is (= "a set" (predicate-name #{"hunter2"}))))))

(deftest rejection
  (let [rejection @#'check/rejection]
    (testing "standard: the predicate named in the message"
      (is (= {:kind :invalid :message "check failed: clojure.core/pos?"} (rejection pos? -1 {}))))
    (testing "standard: :message and :explain"
      (is (= {:kind :invalid :message "negative"} (rejection pos? -1 {:message "negative"})))
      (is (= {:kind :invalid :message "check failed: clojure.core/pos?" :data {:got -1}}
             (rejection pos? -1 {:explain (fn [n] {:got n})}))))
    (testing "edge: a keyword predicate is named as written"
      (is (= "check failed: :ok" (:message (rejection :ok {} {})))))
    (testing "edge: a keyword :explain picks from the value"
      (is (= "nope" (:data (rejection :ok {:reason "nope"} {:explain :reason})))))))

(deftest check-value
  (testing "standard: nil when accepted, the :invalid entry when not"
    (is (nil? (check/check-value pos? 1 {})))
    (is (= :invalid (:kind (check/check-value pos? -1 {})))))
  (testing "edge: a set or keyword is a predicate too; false-y results reject"
    (is (nil? (check/check-value #{:a} :a {})))
    (is (= :invalid (:kind (check/check-value :email {} {}))))))
