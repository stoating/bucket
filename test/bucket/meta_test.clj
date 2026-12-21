(ns bucket.meta-test
  "Tests of bucket.meta, printing a bucket's :meta map, one deftest per
   function: the standard calls first, then the edge cases."
  (:refer-clojure :exclude [print])
  (:require [bucket :as bucket]
            [bucket.log.secret :as secret]
            [bucket.meta :as meta]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [schema-check :refer [misusing]]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(defn- files [dir] (vec (.listFiles (io/file dir))))

(deftest text
  (let [text @#'meta/text]
    (testing "standard: the meta pretty-printed"
      (is (= "{:user \"alice\"}" (str/trim (text (bucket/grab nil :meta {:user "alice"}))))))
    (testing "edge: secrets redacted, lazy values unrealized, nothing cut"
      (let [calls (atom 0)
            printed (text (bucket/grab nil :meta {:token (secret/mark "t0k")
                                                  :rows (map (fn [x] (swap! calls inc) x) (range 3))
                                                  :ids (vec (range 100))}))]
        (is (str/includes? printed ":token <redacted>"))
        (is (str/includes? printed "<lazy, unrealized>"))
        (is (str/includes? printed " 99]"))
        (is (= 0 @calls))))))

(deftest print
  (testing "standard: :stdout prints a header and the meta"
    (let [out (with-out-str (meta/print (bucket/grab nil :meta {:user "alice" :timestamp 1234567890}) :out :stdout))]
      (is (= "\n=== Bucket Metadata ===\n{:user \"alice\", :timestamp 1234567890}\n" out))
      (is (str/includes? out ":user \"alice\""))
      (is (str/includes? out ":timestamp 1234567890"))))
  (testing "standard: nested maps and collections"
    (let [out (with-out-str (meta/print (bucket/grab nil :meta {:user {:name "bob" :id 42} :tags ["important"]}) :out :stdout))]
      (is (str/includes? out "{:name \"bob\", :id 42}"))
      (is (str/includes? out "[\"important\"]"))))
  (testing "standard: :file writes <dir>/<name>-meta.edn, readable back, and says where"
    (let [out (with-out-str (meta/print (bucket/grab nil :meta {:operation "test"}) :out :file :name "job"
                                        :dir th/test-temp-root :timestamp? false))
          file (io/file th/test-temp-root "job-meta.edn")]
      (is (str/includes? out "Metadata written to:"))
      (is (str/includes? out "job-meta.edn"))
      (is (not (str/includes? out "=== Bucket Metadata ===")))
      (is (= {:operation "test"} (edn/read-string (slurp file))))))
  (testing "standard: :both prints and writes"
    (let [dir (str th/test-temp-root "/both")
          out (with-out-str (meta/print (bucket/grab nil :meta {:env "prod"}) :out :both :name "b" :dir dir :timestamp? false))]
      (is (str/includes? out ":env \"prod\""))
      (is (str/includes? out "Metadata written to:"))
      (is (.exists (io/file dir "b-meta.edn")))))
  (testing "standard: a named bucket names the file"
    (let [dir (str th/test-temp-root "/named")]
      (with-out-str (meta/print (bucket/grab nil :name "orders" :meta {:a 1}) :out :file :dir dir :timestamp? false))
      (is (= ["orders-meta.edn"] (map (fn [f] (.getName ^java.io.File f)) (files dir))))))
  (testing "standard: timestamped by default"
    (let [dir (str th/test-temp-root "/ts")]
      (with-out-str (meta/print (bucket/grab nil :meta {:a 1}) :out :file :name "job" :dir dir))
      (is (re-matches #"\d+-job-meta\.edn" (.getName ^java.io.File (first (files dir)))))))
  (testing "edge: :none prints and writes nothing"
    (let [dir (str th/test-temp-root "/none")]
      (is (= "" (with-out-str (meta/print (bucket/grab nil :meta {:x 1}) :out :none :dir dir))))
      (is (empty? (files dir)))))
  (testing "edge: empty meta still prints"
    (is (str/includes? (with-out-str (meta/print (bucket/grab nil) :out :stdout)) "{}")))
  (testing "edge: unknown options and an invalid :out throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"meta/print"
                          (misusing (fn [] (meta/print (bucket/grab nil) :outt :stdout)))))
    (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (meta/print (bucket/grab nil) :out :printer)))))))
