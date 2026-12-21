(ns bucket.wrap.snapshot-test
  "Tests of bucket.wrap.snapshot, the copy of a value an entry keeps, one
   deftest per var: the standard calls first, then the edge cases."
  (:require [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [bucket.wrap.snapshot :as snapshot]
            [clojure.test :refer [deftest is testing]]))

(deftest reference-tags
  (testing "standard: the tag of each reference class (volatiles are told apart by type)"
    (is (= ['atom 'ref 'agent] (map second @#'snapshot/reference-tags)))))

(deftest reference-tag
  (testing "standard: the tag of each reference type"
    (is (= 'atom (@#'snapshot/reference-tag (atom 1))))
    (is (= 'ref (@#'snapshot/reference-tag (ref 1))))
    (is (= 'agent (@#'snapshot/reference-tag (agent 1))))
    (is (= 'volatile (@#'snapshot/reference-tag (volatile! 1)))))
  (testing "edge: anything else has none"
    (is (nil? (@#'snapshot/reference-tag {:a 1})))))

(deftest array?
  (testing "standard: a Java array"
    (is (true? (@#'snapshot/array? (int-array 2)))))
  (testing "edge: a vector, nil"
    (is (false? (@#'snapshot/array? [1 2])))
    (is (false? (@#'snapshot/array? nil)))))

(deftest frozen
  (testing "standard: a reference type as its tag and its value now"
    (is (= "#atom {:n 1}" (pr-str (@#'snapshot/frozen nil (atom {:n 1})))))
    (is (= "#atom [0 ...+2]" (pr-str (@#'snapshot/frozen {:max-items 1} (atom [0 1 2]))))
        "within the limits"))
  (testing "standard: an array as a vector, a StringBuilder as its text"
    (is (= [1 2] (@#'snapshot/frozen nil (int-array [1 2]))))
    (is (= "ab" (@#'snapshot/frozen nil (StringBuilder. "ab")))))
  (testing "standard: anything else as it is"
    (is (= {:a 1} (@#'snapshot/frozen nil {:a 1})))))

(deftest copied
  (testing "standard: limits: cut to them, :realize from *limits* unless given"
    (is (= [0 1 '...+98] (@#'snapshot/copied (vec (range 100)) {:max-items 2})))
    (is (= "<lazy, unrealized>" (pr-str (@#'snapshot/copied (map inc [1]) {:max-items 2}))))
    (is (= '(2) (@#'snapshot/copied (map inc [1]) {:realize :all}))))
  (testing "standard: no limits: whole, lazy parts as *limits* allows"
    (is (= (vec (range 100)) (@#'snapshot/copied (vec (range 100)) nil)))
    (is (= "<lazy, unrealized>" (pr-str (@#'snapshot/copied (map inc [1]) nil))))))

(deftest unloggable
  (testing "standard: the exception's class"
    (is (= "ExceptionInfo" (snapshot/unloggable (ex-info "no" {}))))))

(deftest snapshot
  (testing "standard: data as it is"
    (is (= [1 "two" {:three 3}] (snapshot/snapshot [1 "two" {:three 3}]))))
  (testing "standard: a value's own limits are kept for the printing"
    (is (= {::limit/limits false} (meta (snapshot/snapshot (limit/unlimited [1]))))))
  (testing "standard: marked values, flagged keys and likely secrets redacted"
    (is (= "[<redacted> {:conn-str <redacted>, :password <redacted>, :host \"db\"}]"
           (binding [secret/*secret-keys* #{:conn-str}]
             (pr-str (snapshot/snapshot [(secret/mark "pw") {:conn-str "c" :password "p" :host "db"}]))))))
  (testing "edge: revealed secret text hidden"
    (is (= ["Bearer <redacted>"]
           (secret/with-revealed ["s3cr3t"] (fn [] (snapshot/snapshot ["Bearer s3cr3t"]))))))
  (testing "edge: an atom keeps the state it had, its value redacted like any other"
    (let [state (atom {:n 1 :api-key "k"})
          kept (snapshot/snapshot [state])]
      (swap! state assoc :n 99)
      (is (= "[#atom {:n 1, :api-key <redacted>}]" (pr-str kept)))))
  (testing "edge: lazy parts not realized, so an infinite sequence is safe"
    (is (= "(0 <unrealized>)" (pr-str (snapshot/snapshot (let [xs (range)] (dorun 0 xs) xs))))))
  (testing "edge: no size limits: those are the printing's"
    (is (= 100 (count (snapshot/snapshot (vec (range 100))))))))

