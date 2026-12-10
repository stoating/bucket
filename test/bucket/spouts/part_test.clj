(ns bucket.spouts.part-test
  "Tests for printing one part of a bucket (bucket.spouts.part)."
  (:refer-clojure :exclude [print])
  (:require [bucket :as bucket]
            [bucket.log.secret :as secret]
            [bucket.spouts.part :as part]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(deftest printable
  (let [printable @#'part/printable]
    (testing "takes the part out of the bucket"
      (is (= 42 (printable :value (bucket/grab 42))))
      (is (= "job" (printable :name (bucket/grab 1 :name "job")))))
    (testing "redacts secrets"
      (is (= {:password secret/redacted}
             (printable :value (bucket/grab {:password (secret/mark "hunter2")})))))))

(deftest ->stdout
  (let [out-str (with-out-str (part/->stdout :value (bucket/grab {:a 1})))]
    (is (str/includes? out-str "=== Bucket Value ==="))
    (is (str/includes? out-str "{:a 1}"))))

(deftest default-dir
  (let [default-dir @#'part/default-dir]
    (is (= "out/job" (default-dir :value (bucket/grab 1 :name "job"))))
    (is (= "id" (default-dir :id (bucket/grab 1))))))

(deftest ->file
  (testing "writes <name>-<part>.edn and returns the bucket"
    (let [bk (bucket/grab {:a 1} :name "job")
          out-str (with-out-str
                    (is (= bk (part/->file :value bk :dir th/test-temp-root :timestamp? false))))
          file (io/file th/test-temp-root "job-value.edn")]
      (is (.exists file))
      (is (= "{:a 1}\n" (slurp file)))
      (is (str/includes? out-str "Value written to:")))))

(deftest print
  (testing "follows :out"
    (let [bk (bucket/grab 1 :name "job")]
      (is (str/includes? (with-out-str (part/print :id bk :out :stdout)) (:id bk)))
      (is (= "" (with-out-str (part/print :id bk :out :none))))))
  (testing "unknown parts and options throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"part/print: invalid :part :logs"
                          (part/print :logs (bucket/grab 1) :out :stdout)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"part/print: unknown option :outt"
                          (part/print :value (bucket/grab 1) :outt :stdout)))))
