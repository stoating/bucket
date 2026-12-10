(ns bucket.log.secret-test
  "The helpers behind redact and likely-secret? in bucket.log.secret."
  (:require [bucket.log.secret :as secret]
            [clojure.test :refer [deftest is testing]]))

(deftest hide-secret
  (testing "a marked secret becomes the placeholder"
    (is (= secret/redacted (secret/hide-secret #{} (secret/mark "hunter2"))))
    (is (= secret/redacted (secret/hide-secret #{"hunter2"} (secret/mark {:pw "x"})))))

  (testing "strings have revealed strings hidden"
    (is (= secret/redacted (secret/hide-secret #{"hunter2"} "hunter2"))
        "a string that is a revealed secret becomes the placeholder")
    (is (= (str "pw=" secret/redacted ";")
           (secret/hide-secret #{"hunter2"} "pw=hunter2;"))
        "revealed strings inside text are replaced"))

  (testing "nothing changes without revealed strings, or for non-strings"
    (is (= "pw=hunter2" (secret/hide-secret #{} "pw=hunter2")))
    (is (= 42 (secret/hide-secret #{"hunter2"} 42)))
    (is (= [:a] (secret/hide-secret #{"hunter2"} [:a])))
    (is (nil? (secret/hide-secret #{"hunter2"} nil)))))

(deftest contains-word?
  (testing "matches a whole word"
    (is (true? (secret/contains-word? "my pin here" "pin")))
    (is (true? (secret/contains-word? "pin" "pin")))
    (is (true? (secret/contains-word? "user_pin" "pin")) "_ is not a letter or digit")
    (is (true? (secret/contains-word? "pin-code" "pin"))))

  (testing "not inside a longer word"
    (is (false? (secret/contains-word? "spinning" "pin")))
    (is (false? (secret/contains-word? "pin2" "pin")))
    (is (false? (secret/contains-word? "section" "sec"))))

  (testing "case-sensitive"
    (is (false? (secret/contains-word? "PIN" "pin")))))

(deftest matches-ignoring-case?
  (is (true? (secret/matches-ignoring-case? "API_KEY" "api.*key")))
  (is (true? (secret/matches-ignoring-case? "my-api-value" "api.*val")))
  (is (false? (secret/matches-ignoring-case? "key-api" "api.*key")))
  (is (false? (secret/matches-ignoring-case? "" "api.*key"))))

(deftest likely-secret?-returns-a-boolean
  (is (true? (secret/likely-secret? "api_key_value")))
  (is (true? (secret/likely-secret? "https://user:pw@host")))
  (is (false? (secret/likely-secret? "hello world"))))
