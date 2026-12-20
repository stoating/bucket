(ns bucket.log.secret-test
  "The helpers behind redact and likely-secret? in bucket.log.secret."
  (:require [bucket.log.secret :as secret]
            [clojure.test :refer [deftest is testing]]))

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
