(ns bucket.log.secret.hide-test
  "Helpers in bucket.log.secret.hide."
  (:require [bucket.log.secret :as secret]
            [bucket.log.secret.hide :as hide]
            [clojure.test :refer [deftest is testing]]))

(defrecord Conn [host password-ish])

(deftest hide-secret
  (testing "a marked secret becomes the placeholder"
    (is (= secret/redacted (hide/hide-secret #{} (secret/mark "hunter2"))))
    (is (= secret/redacted (hide/hide-secret #{"hunter2"} (secret/mark {:pw "x"})))))

  (testing "strings have revealed strings hidden"
    (is (= secret/redacted (hide/hide-secret #{"hunter2"} "hunter2"))
        "a string that is a revealed secret becomes the placeholder")
    (is (= (str "pw=" secret/redacted ";")
           (hide/hide-secret #{"hunter2"} "pw=hunter2;"))
        "revealed strings inside text are replaced"))

  (testing "nothing changes without revealed strings, or for non-strings"
    (is (= "pw=hunter2" (hide/hide-secret #{} "pw=hunter2")))
    (is (= 42 (hide/hide-secret #{"hunter2"} 42)))
    (is (= [:a] (hide/hide-secret #{"hunter2"} [:a])))
    (is (nil? (hide/hide-secret #{"hunter2"} nil)))))

(deftest redact-keys-walks-structures
  (testing "redacts flagged keys inside maps, vectors, sets and records"
    (is (= [{:a 1 :s secret/redacted}
            #{{:s secret/redacted}}
            (list {:x {:s secret/redacted}})]
           (hide/redact-keys [{:a 1 :s "x"} #{{:s "y"}} (list {:x {:s "z"}})] #{:s})))
    (let [r (hide/redact-keys (->Conn "h" "p") #{:password-ish})]
      (is (instance? Conn r))
      (is (= secret/redacted (:password-ish r)))))
  (testing "no flagged keys leaves data untouched"
    (let [data {:s "x"}]
      (is (identical? data (hide/redact-keys data #{})))))
  (testing "string and keyword keys are distinct"
    (is (= {"s" "x" :s secret/redacted}
           (hide/redact-keys {"s" "x" :s "y"} #{:s})))))
