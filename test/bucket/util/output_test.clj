(ns bucket.util.output-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.meta :as meta]
            [clojure.test :refer [deftest is testing]]
            [test-helpers]
            [bucket.util.output :as output]))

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
    (is (= {:error-exit 1} (output/check-options! "f" #{:error-exit} {:error-exit 1})))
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

(deftest part-name
  (is (= "job-meta" (output/part-name (bucket/grab 1 :name "job") nil "meta")) "the bucket's name")
  (is (= "report-meta" (output/part-name (bucket/grab 1 :name "job") "report" "meta")) "a name given wins")
  (let [unnamed (bucket/grab 1)]
    (is (= (str (:id unnamed) "-value") (output/part-name unnamed nil "value")) "else the bucket's id")))

(deftest sink-name
  (is (= "job" (output/sink-name (bucket/grab 1 :name "job"))))
  (is (nil? (output/sink-name (bucket/grab 1))))
  (is (nil? (output/sink-name [])) "a log or error vector has no name"))

(deftest output-dir
  (let [output-dir @#'output/output-dir]
    (is (= "mine" (output-dir "mine" "job" "logs")) "a :dir given wins")
    (is (= "out/job" (output-dir nil "job" "logs")) "else out/<bucket-name>")
    (is (= "logs" (output-dir nil nil "logs")) "else the default")))

(deftest write-file!
  (let [dir (str test-helpers/test-temp-root "/write")]
    (try
      (testing "<base>.<ext> in the directory given"
        (is (= (str dir "/job-traces.jsonl")
               (output/write-file! "x" {:dir dir :base "job-traces" :timestamp? false :type "traces" :ext "jsonl"})))
        (is (= "x" (slurp (str dir "/job-traces.jsonl")))))
      (testing "without a base, <type>.<ext>"
        (is (= (str dir "/traces.jsonl")
               (output/write-file! "y" {:dir dir :timestamp? false :type "traces" :ext "jsonl"}))))
      (testing "a nil :timestamp? (an option the user left out) means the default, a timestamp"
        (let [path (output/write-file! "z" {:dir dir :base "job" :timestamp? nil :type "t" :ext "txt"})]
          (is (re-find #"/\d{8}.*-job\.txt$" path) path)))
      (finally (test-helpers/delete-test-temp!)))))

(deftest capturing
  (testing "what the thunk returns and the non-blank lines it printed"
    (is (= [:x ["a" "b"]] (output/capturing (fn [] (println "a") (println) (println "  ") (println "b") :x)))))
  (testing "without capture, output goes to *out*"
    (is (= "a\n" (with-out-str (is (= [:x []] (output/capturing false (fn [] (println "a") :x))))))))
  (testing "a failure caught inside the thunk keeps what was printed before it"
    (is (= [:caught ["before"]]
           (output/capturing (fn [] (println "before") (try (throw (ex-info "boom" {})) (catch Exception _ :caught)))))))
  (testing "a thunk that throws keeps nothing: catching is the caller's choice"
    (is (thrown? clojure.lang.ExceptionInfo (output/capturing (fn [] (throw (ex-info "boom" {}))))))))
