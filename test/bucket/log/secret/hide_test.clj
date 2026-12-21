(ns bucket.log.secret.hide-test
  "Tests of bucket.log.secret.hide, hiding secrets in text and data, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket.log.secret :as secret]
            [bucket.log.secret.hide :as hide]
            [clojure.test :refer [deftest is testing]]))

(defrecord Conn [host password-ish])

(deftest scrub-with
  (testing "standard: each revealed string replaced in the text"
    (is (= "pw=<redacted>;" (hide/scrub-with #{"hunter2"} "pw=hunter2;"))))
  (testing "edge: strings shorter than min-scrub-length are left in the text"
    (is (= 4 hide/min-scrub-length))
    (is (= "abc abcd!" (hide/scrub-with #{"abc"} "abc abcd!")))
    (is (= "abc <redacted>!" (hide/scrub-with #{"abcd"} "abc abcd!"))))
  (testing "edge: not text, or nothing revealed"
    (is (= [1] (hide/scrub-with #{"hunter2"} [1])))
    (is (= "hunter2" (hide/scrub-with #{} "hunter2")))))

(deftest scrub-value
  (testing "standard: a value that is a revealed string becomes the placeholder"
    (is (= secret/redacted (hide/scrub-value #{"ab"} "ab"))))
  (testing "standard: text has them replaced"
    (is (= "x <redacted>" (hide/scrub-value #{"hunter2"} "x hunter2"))))
  (testing "edge: nothing revealed"
    (is (= "x" (hide/scrub-value #{} "x")))))

(deftest scrub-data
  (testing "standard: strings at any depth"
    (is (= [{:k secret/redacted}] (hide/scrub-data #{"hunter2"} [{:k "hunter2"}]))))
  (testing "edge: nothing revealed returns the very same data"
    (let [data [{:k "hunter2"}]]
      (is (identical? data (hide/scrub-data #{} data))))))

(deftest redact-keys
  (testing "standard: flagged keys inside maps, vectors, sets and lists"
    (is (= [{:a 1 :s secret/redacted}
            #{{:s secret/redacted}}
            (list {:x {:s secret/redacted}})]
           (hide/redact-keys [{:a 1 :s "x"} #{{:s "y"}} (list {:x {:s "z"}})] #{:s}))))
  (testing "standard: records keep their type"
    (let [r (hide/redact-keys (->Conn "h" "p") #{:password-ish})]
      (is (instance? Conn r))
      (is (= secret/redacted (:password-ish r)))))
  (testing "edge: no flagged keys leaves data untouched"
    (let [data {:s "x"}]
      (is (identical? data (hide/redact-keys data #{})))))
  (testing "edge: string and keyword keys are distinct"
    (is (= {"s" "x" :s secret/redacted}
           (hide/redact-keys {"s" "x" :s "y"} #{:s})))))

(deftest hide-secret
  (testing "standard: a marked secret becomes the placeholder"
    (is (= secret/redacted (hide/hide-secret #{} (secret/mark "hunter2"))))
    (is (= secret/redacted (hide/hide-secret #{"hunter2"} (secret/mark {:pw "x"})))))
  (testing "standard: strings have revealed strings hidden"
    (is (= secret/redacted (hide/hide-secret #{"hunter2"} "hunter2")))
    (is (= (str "pw=" secret/redacted ";") (hide/hide-secret #{"hunter2"} "pw=hunter2;"))))
  (testing "edge: nothing changes without revealed strings, or for non-strings"
    (is (= "pw=hunter2" (hide/hide-secret #{} "pw=hunter2")))
    (is (= 42 (hide/hide-secret #{"hunter2"} 42)))
    (is (= [:a] (hide/hide-secret #{"hunter2"} [:a])))
    (is (nil? (hide/hide-secret #{"hunter2"} nil)))))
