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

(deftest reveal-all
  (testing "secrets are replaced at any depth of maps, vectors, sets and lists"
    (let [[x found] (secret/reveal-all {:a [1 (secret/mark "s1")]
                                        :b #{(secret/mark "s2")}
                                        :c (list (secret/mark "s3"))})]
      (is (= {:a [1 "s1"] :b #{"s2"} :c '("s3")} x))
      (is (= #{"s1" "s2" "s3"} (set found)))))
  (testing "data without secrets comes back as the very same object"
    (secret/mark "anything")                          ; so the walk runs at all
    (let [data {:a [1 2] :b #{3} :c '(4)}]
      (is (identical? data (first (secret/reveal-all data))))))
  (testing "rebuilt sets and lists keep their metadata"
    (let [[x _] (secret/reveal-all (with-meta #{(secret/mark "s")} {:m 1}))]
      (is (= {:m 1} (meta x)))))
  (testing "lazy sequences are not entered"
    (let [calls (atom 0)
          xs (map (fn [x] (swap! calls inc) x) [1 2])]
      (secret/reveal-all [xs])
      (is (= 0 @calls)))))

(deftest update-changed-entries
  (let [update-changed-entries @#'secret/update-changed-entries
        v [1 2 3]]
    (is (identical? v (update-changed-entries v identity)))
    (is (= [1 20 3] (update-changed-entries v (fn [x] (if (= x 2) 20 x)))))
    (is (= {:a 10 :b 2} (update-changed-entries {:a 1 :b 2} (fn [x] (if (= x 1) 10 x)))))))

(deftest rebuild-if-changed
  (let [rebuild-if-changed @#'secret/rebuild-if-changed
        xs (with-meta '(1 2) {:m 1})]
    (is (identical? xs (rebuild-if-changed xs (vec xs) (fn [items] (apply list items)))))
    (let [ys (rebuild-if-changed xs [1 3] (fn [items] (apply list items)))]
      (is (= '(1 3) ys))
      (is (= {:m 1} (meta ys))))))
