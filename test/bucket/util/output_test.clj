(ns bucket.util.output-test
  "Tests of bucket.util.output, where the print functions send their text,
   one deftest per function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.meta :as meta]
            [bucket.util.output :as output]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [schema-check :refer [misusing]]
            [test-helpers]))

(use-fixtures :each test-helpers/clean-test-temp-fixture)

(defn- in-temp
  "A path under the test folder."
  [path]
  (str test-helpers/test-temp-root "/" path))

(deftest capturing
  (testing "standard: what the thunk returns and the non-blank lines it printed"
    (is (= [:x ["a" "b"]] (output/capturing (fn [] (println "a") (println) (println "  ") (println "b") :x)))))
  (testing "standard: without capture, output goes to *out*"
    (is (= "a\n" (with-out-str (is (= [:x []] (output/capturing false (fn [] (println "a") :x))))))))
  (testing "edge: a failure caught inside the thunk keeps what was printed before it"
    (is (= [:caught ["before"]]
           (output/capturing (fn [] (println "before") (try (throw (ex-info "boom" {})) (catch Exception _ :caught)))))))
  (testing "edge: a thunk that throws keeps nothing: catching is the caller's choice"
    (is (thrown? clojure.lang.ExceptionInfo (output/capturing (fn [] (throw (ex-info "boom" {})))))))
  (testing "edge: a last line without a newline is kept; nil capture? captures nothing"
    (is (= [nil ["tail"]] (output/capturing (fn [] (print "tail") nil))))
    (is (= "a\n" (with-out-str (output/capturing nil (fn [] (println "a"))))))))

(deftest check-options!
  (testing "standard: the print options and the extra keys are accepted"
    (is (= {:out :stdout :dir "d" :name "n" :timestamp? false}
           (output/check-options! "f" #{} {:out :stdout :dir "d" :name "n" :timestamp? false})))
    (is (= {:error-exit 1} (output/check-options! "f" #{:error-exit} {:error-exit 1}))))
  (testing "standard: unknown keys and an invalid :out throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: unknown option :outt"
                          (output/check-options! "f" #{} {:outt :stdout})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :out :console\. Expected one of :none, :stdout, :file, :both"
                          (output/check-options! "f" #{} {:out :console}))))
  (testing "standard: in use, every print function rejects unknown options and modes"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/print: unknown option :outt"
                          (misusing (fn [] (log/print [] :outt :stdout)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"meta/print: invalid :out :console"
                          (misusing (fn [] (meta/print (bucket/grab 1) :out :console)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bucket/print: invalid :out :console"
                          (misusing (fn [] (bucket/print (bucket/grab 1) :out :console))))))
  (testing "edge: nil options are an empty map"
    (is (= {} (output/check-options! "f" #{} nil))))
  (testing "edge: :out given as nil is invalid, not the default"
    (is (thrown? clojure.lang.ExceptionInfo (output/check-options! "f" #{} {:out nil})))))

(deftest labeled-name
  (testing "standard: <name>-<label>"
    (is (= "job-logs" (output/labeled-name "job" "logs"))))
  (testing "edge: nil without a name"
    (is (nil? (output/labeled-name nil "logs")))))

(deftest part-name
  (testing "standard: the bucket's name"
    (is (= "job-meta" (output/part-name (bucket/grab 1 :name "job") nil "meta"))))
  (testing "standard: a name given wins"
    (is (= "report-meta" (output/part-name (bucket/grab 1 :name "job") "report" "meta"))))
  (testing "edge: else the bucket's id"
    (let [unnamed (bucket/grab 1)]
      (is (= (str (:id unnamed) "-value") (output/part-name unnamed nil "value")))))
  (testing "edge: no bucket and no name"
    (is (nil? (output/part-name nil nil "value")))))

(deftest sink-name
  (testing "standard: a bucket's :name"
    (is (= "job" (output/sink-name (bucket/grab 1 :name "job")))))
  (testing "edge: an unnamed bucket, and a log or error vector, have none"
    (is (nil? (output/sink-name (bucket/grab 1))))
    (is (nil? (output/sink-name [])))))

(deftest output-dir
  (let [output-dir @#'output/output-dir]
    (testing "standard: a :dir given wins"
      (is (= "mine" (output-dir "mine" "job" "logs"))))
    (testing "standard: else out/<bucket-name>"
      (is (= "out/job" (output-dir nil "job" "logs"))))
    (testing "edge: else the default, which may be nil"
      (is (= "logs" (output-dir nil nil "logs")))
      (is (nil? (output-dir nil nil nil))))))

(deftest write-text!
  (testing "standard: writes the text and returns the path"
    (let [path (in-temp "a.txt")]
      (is (= path (output/write-text! path "hello")))
      (is (= "hello" (slurp path)))))
  (testing "edge: makes missing directories"
    (let [path (in-temp "deep/er/b.txt")]
      (is (= path (output/write-text! path "x")))
      (is (= "x" (slurp path)))))
  (testing "edge: overwrites a file that is there"
    (let [path (in-temp "c.txt")]
      (output/write-text! path "first")
      (is (= "second" (slurp (output/write-text! path "second")))))))

(deftest write-file!
  (let [dir (in-temp "write")]
    (testing "standard: <base>.<ext> in the directory given"
      (is (= (str dir "/job-traces.jsonl")
             (output/write-file! "x" {:dir dir :base "job-traces" :timestamp? false :type "traces" :ext "jsonl"})))
      (is (= "x" (slurp (str dir "/job-traces.jsonl")))))
    (testing "standard: without a base, <type>.<ext>"
      (is (= (str dir "/traces.jsonl")
             (output/write-file! "y" {:dir dir :timestamp? false :type "traces" :ext "jsonl"}))))
    (testing "edge: a nil :timestamp? (an option the user left out) means the default, a timestamp"
      (let [path (output/write-file! "z" {:dir dir :base "job" :timestamp? nil :type "t" :ext "txt"})]
        (is (re-find #"/\d{15}-job\.txt$" path) path)))))

(deftest emit!
  (let [calls (atom [])
        emit (fn [out]
               (reset! calls [])
               (output/emit! out
                             (fn [] (swap! calls conj :stdout) :s)
                             (fn [] (swap! calls conj :file) :f)))]
    (testing "standard: each mode calls its side"
      (is (= :s (emit :stdout)))
      (is (= [:stdout] @calls))
      (is (= :f (emit :file)))
      (is (= [:file] @calls)))
    (testing "standard: :both calls stdout first, then the file"
      (is (= :f (emit :both)))
      (is (= [:stdout :file] @calls)))
    (testing "edge: :none calls neither"
      (is (nil? (emit :none)))
      (is (= [] @calls)))))

(deftest show!
  (testing "standard: under a header, after a blank line"
    (is (= "\nLOGS\nline one\n" (with-out-str (output/show! "LOGS" "line one\n")))))
  (testing "standard: without a header, the text and a newline"
    (is (= "text\n" (with-out-str (output/show! nil "text")))))
  (testing "edge: blank text without a header prints nothing"
    (is (= "" (with-out-str (output/show! nil "  ")))))
  (testing "edge: a header is printed even over empty text"
    (is (= "\nLOGS\n" (with-out-str (output/show! "LOGS" ""))))))

(deftest print-part!
  (let [dir (in-temp "parts")]
    (testing "standard: :out :stdout prints under the header"
      (is (= "\nMETA\n{:a 1}" (with-out-str (output/print-part! "{:a 1}" {:out :stdout} {:header "META" :type "meta" :ext "edn"})))))
    (testing "standard: :out :file writes the file, announcing it when asked"
      (let [printed (with-out-str
                      (output/print-part! "{:a 1}" {:out :file :dir dir :timestamp? false}
                                          {:type "meta" :ext "edn" :announce "wrote meta"}))]
        (is (= (str "wrote meta: " dir "/meta.edn\n") printed))
        (is (= "{:a 1}" (slurp (str dir "/meta.edn"))))))
    (testing "standard: :file-text changes only what goes in the file"
      (with-out-str (output/print-part! "shown" {:out :both :dir dir :timestamp? false}
                                        {:type "t" :ext "txt" :file-text (fn [text] (str text " (file)"))}))
      (is (= "shown (file)" (slurp (str dir "/t.txt")))))
    (testing "edge: :out defaults to :both"
      (let [printed (with-out-str (output/print-part! "both" {:dir dir :timestamp? false} {:type "b" :ext "txt"}))]
        (is (= "both\n" printed))
        (is (= "both" (slurp (str dir "/b.txt"))))))
    (testing "edge: nil text does nothing at all"
      (is (nil? (output/print-part! nil {:out :both :dir dir} {:type "n" :ext "txt"})))
      (is (false? (.exists (java.io.File. (str dir "/n.txt"))))))))
