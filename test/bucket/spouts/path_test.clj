(ns bucket.spouts.path-test
  "Tests of bucket.spouts.path, the standard path function, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.spouts.path :as path]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(def ^:private at (java.time.Instant/parse "2026-12-17T10:00:00Z"))

(deftest path-keys
  (testing "standard: the options"
    (is (= #{:dir :name :timestamp?} @#'path/path-keys))))

(deftest path
  (let [job (bucket/grab 1 :name "job")
        info {:bucket job :part :logs :ext "jsonl" :time at}]
    (testing "standard: ./<timestamp>-<name>-<part>.<ext>"
      (is (re-matches #"\./\d{15}-job-logs\.jsonl" ((path/path) info))))
    (testing "standard: each option"
      (is (= "out/nightly-logs.jsonl" ((path/path :dir "out" :name "nightly" :timestamp? false) info))))
    (testing "edge: the bucket's id without a name"
      (let [unnamed (bucket/grab 1)]
        (is (= (str "./" (:id unnamed) "-value.edn")
               ((path/path :timestamp? false) (assoc info :bucket unnamed :part :value :ext "edn"))))))
    (testing "edge: the same time gives the same timestamp for every part"
      (let [p (path/path)]
        (is (= (subs (p info) 0 17) (subs (p (assoc info :part :value :ext "edn")) 0 17)))))
    (testing "edge: a trailing slash in :dir is kept as given"
      (is (= "out//job-logs.jsonl" ((path/path :dir "out/" :timestamp? false) info))))
    (testing "edge: checked"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spouts/path: unknown option :directory"
                            (misusing (fn [] (path/path :directory "x")))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spouts/path: :timestamp\? must be true or false"
                            (misusing (fn [] (path/path :timestamp? "no"))))))))
