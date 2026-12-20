(ns bucket.wrap.snapshot-test
  "Helpers in bucket.wrap.snapshot."
  (:require [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [bucket.wrap.snapshot :as snapshot]
            [clojure.test :refer [deftest is testing]]))

(deftest reference-tag
  (is (= 'atom (@#'snapshot/reference-tag (atom 1))))
  (is (= 'ref (@#'snapshot/reference-tag (ref 1))))
  (is (= 'agent (@#'snapshot/reference-tag (agent 1))))
  (is (= 'volatile (@#'snapshot/reference-tag (volatile! 1))))
  (is (nil? (@#'snapshot/reference-tag {:a 1}))))

(deftest array?
  (is (@#'snapshot/array? (int-array 2)))
  (is (not (@#'snapshot/array? [1 2])))
  (is (not (@#'snapshot/array? nil))))

(deftest frozen
  (testing "a reference type as its tag and its value now"
    (is (= "#atom {:n 1}" (pr-str (@#'snapshot/frozen nil (atom {:n 1})))))
    (is (= "#atom [0 ...+2]" (pr-str (@#'snapshot/frozen {:max-items 1} (atom [0 1 2]))))
        "within the limits"))
  (testing "an array as a vector, a StringBuilder as its text"
    (is (= [1 2] (@#'snapshot/frozen nil (int-array [1 2]))))
    (is (= "ab" (@#'snapshot/frozen nil (StringBuilder. "ab")))))
  (testing "anything else as it is"
    (is (= {:a 1} (@#'snapshot/frozen nil {:a 1})))))

(deftest copied
  (testing "no limits: whole, lazy parts as *limits* allows"
    (is (= (vec (range 100)) (@#'snapshot/copied (vec (range 100)) nil)))
    (is (= "<lazy, unrealized>" (pr-str (@#'snapshot/copied (map inc [1]) nil)))))
  (testing "limits: cut to them, :realize from *limits* unless given"
    (is (= [0 1 '...+98] (@#'snapshot/copied (vec (range 100)) {:max-items 2})))
    (is (= "<lazy, unrealized>" (pr-str (@#'snapshot/copied (map inc [1]) {:max-items 2}))))
    (is (= '(2) (@#'snapshot/copied (map inc [1]) {:realize :all})))))

(deftest unloggable
  (is (= "ExceptionInfo" (@#'snapshot/unloggable (ex-info "no" {})))))

(deftest snapshot
  (testing "data as it is"
    (is (= [1 "two" {:three 3}] (snapshot/snapshot [1 "two" {:three 3}]))))
  (testing "marked values, flagged keys and likely secrets redacted"
    (is (= "[<redacted> {:conn-str <redacted>, :password <redacted>, :host \"db\"}]"
           (binding [secret/*secret-keys* #{:conn-str}]
             (pr-str (snapshot/snapshot [(secret/mark "pw") {:conn-str "c" :password "p" :host "db"}]))))))
  (testing "revealed secret text hidden"
    (is (= ["Bearer <redacted>"]
           (secret/with-revealed ["s3cr3t"] (fn [] (snapshot/snapshot ["Bearer s3cr3t"]))))))
  (testing "an atom keeps the state it had, its value redacted like any other"
    (let [state (atom {:n 1 :api-key "k"})
          kept (snapshot/snapshot [state])]
      (swap! state assoc :n 99)
      (is (= "[#atom {:n 1, :api-key <redacted>}]" (pr-str kept)))))
  (testing "lazy parts not realized, so an infinite sequence is safe"
    (is (= "(0 <unrealized>)" (pr-str (snapshot/snapshot (let [xs (range)] (dorun 0 xs) xs))))))
  (testing "no size limits: those are the printing's"
    (is (= 100 (count (snapshot/snapshot (vec (range 100)))))))
  (testing "a value's own limits are kept for the printing"
    (is (= {::limit/limits false} (meta (snapshot/snapshot (limit/unlimited [1])))))))

