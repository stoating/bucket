(ns util.output-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.meta :as meta]
            [clojure.test :refer [deftest is testing]]
            [test-helpers]
            [util.output :as output]))

(deftest file-args
  (testing "only the file options that were given, as keyword arguments"
    (is (= {:dir "out" :timestamp? false}
           (apply hash-map (output/file-args {:dir "out" :timestamp? false :out :both :name nil}))))
    (is (empty? (output/file-args {})))))

(deftest emit!
  (let [calls (atom [])
        emit (fn [out]
               (reset! calls [])
               (output/emit! out
                             (fn [] (swap! calls conj :stdout) :s)
                             (fn [] (swap! calls conj :file) :f)))]
    (is (nil? (emit :none)))
    (is (= [] @calls))
    (is (= :s (emit :stdout)))
    (is (= [:stdout] @calls))
    (is (= :f (emit :file)))
    (is (= [:file] @calls))
    (is (= :f (emit :both)))
    (is (= [:stdout :file] @calls) "stdout first, then the file")))

(deftest check-options!
  (testing "the print options and the extra keys are accepted"
    (is (= {:out :stdout :dir "d" :name "n" :timestamp? false}
           (output/check-options! "f" #{} {:out :stdout :dir "d" :name "n" :timestamp? false})))
    (is (= {:exit :fail} (output/check-options! "f" #{:exit} {:exit :fail})))
    (is (= {} (output/check-options! "f" #{} nil))))
  (testing "unknown keys and an invalid :out throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: unknown option :outt"
                          (output/check-options! "f" #{} {:outt :stdout})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :out :console"
                          (output/check-options! "f" #{} {:out :console})))))

(deftest print-functions-check-their-options
  (testing "every print function rejects unknown options and modes"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/print: unknown option :outt"
                          (log/print [] :outt :stdout)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"meta/print: invalid :out :console"
                          (meta/print (bucket/grab 1) :out :console)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bucket/print: invalid :out :console"
                          (bucket/print (bucket/grab 1) :out :console)))))

(deftest labeled-name
  (is (= "job-logs" (output/labeled-name "job" "logs")))
  (is (nil? (output/labeled-name nil "logs"))))

(deftest write-file!
  (let [dir (str test-helpers/test-temp-root "/write")]
    (try
      (testing "<name>-<type>.<ext> in the directory given"
        (is (= (str dir "/job-traces.jsonl")
               (output/write-file! [] "x" {:dir dir :name "job" :timestamp? false :type "traces" :ext "jsonl"})))
        (is (= "x" (slurp (str dir "/job-traces.jsonl")))))
      (testing "without a name, <type>.<ext>"
        (is (= (str dir "/traces.jsonl")
               (output/write-file! [] "y" {:dir dir :timestamp? false :type "traces" :ext "jsonl"}))))
      (finally (test-helpers/delete-test-temp!)))))
