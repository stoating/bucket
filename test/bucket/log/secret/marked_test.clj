(ns bucket.log.secret.marked-test
  "Tests of bucket.log.secret.marked, the Secret type: the standard uses
   first, then the edge cases."
  (:require [bucket.log.secret.marked :as marked]
            [clojure.pprint :as pp]
            [clojure.test :refer [deftest is testing]]))

(deftest Secret
  (let [s (marked/->Secret "hunter2")]
    (testing "standard: derefs to the value, prints as <redacted> every way"
      (is (= "hunter2" @s))
      (is (= "<redacted>" (str s) (pr-str s) (print-str s)))
      (is (= "<redacted>\n" (with-out-str (pp/pprint s)))))
    (testing "edge: inside data (print-dup: see marked-jvm-test)"
      (is (= "[<redacted>]" (pr-str [s]))))
    (testing "edge: equal and hashed by the value inside"
      (is (= s (marked/->Secret "hunter2")))
      (is (not= s "hunter2"))
      (is (= (hash s) (hash (marked/->Secret "hunter2")))))))

(deftest redacted
  (testing "standard: the placeholder symbol"
    (is (= '<redacted> marked/redacted))))

(deftest secret?
  (testing "standard: true for a Secret"
    (is (true? (marked/secret? (marked/->Secret 1)))))
  (testing "edge: false for anything else"
    (is (false? (marked/secret? marked/redacted)))
    (is (false? (marked/secret? nil)))))
