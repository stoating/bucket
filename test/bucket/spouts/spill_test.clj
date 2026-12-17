(ns bucket.spouts.spill-test
  "Tests for bucket spouts spill function."
  (:require [bucket :as bucket]
            [bucket.error :as error]
            [bucket.log :as log]
            [bucket.log.entry :as log-entry]
            [bucket.spouts :as spouts]
            [bucket.wrap :as wrap]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [cheshire.core :as json]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(defn- file-names
  "The names of the files in the test directory."
  []
  (->> (.listFiles (io/file th/test-temp-root))
       (map (fn [file] (.getName file)))
       set))

(defn- in-temp
  "A path function writing to the test directory, files named after `name`."
  [name]
  (spouts/path :dir th/test-temp-root :name name :timestamp? false))

(defn- failed-bucket-with-everything
  "A bucket with a log, meta and an error, to see where each part is spilled."
  []
  (bucket/grab "value"
               :logs [(log-entry/make "A log line")]
               :meta {:owner "alice"}
               :errors [{:message "An error line"}]))

(deftest spill-default-test
  (testing "the logs, errors and value, on stdout only; meta is off"
    (let [out-str (with-out-str
                    (is (= "value" (spouts/spill (failed-bucket-with-everything)))))]
      (is (.contains out-str "A log line"))
      (is (.contains out-str "An error line"))
      (is (.contains out-str "=== Bucket Value ==="))
      (is (not (.contains out-str "written to:")))
      (is (not (.contains out-str "alice")))
      (is (empty? (file-names)) "no files by default")))
  (testing "files are JSON lines by default, once asked for"
    (with-out-str (spouts/spill (failed-bucket-with-everything)
                                :file {:parts [:logs :errors :value] :path (in-temp "job")}))
    (is (= #{"job-logs.jsonl" "job-errors.jsonl" "job-value.edn"} (file-names)))))

(deftest spill-stdout-test
  (testing ":stdout lists the parts printed to stdout"
    (let [out-str (with-out-str
                    (spouts/spill (failed-bucket-with-everything) :stdout [:logs :meta]))]
      (is (.contains out-str "A log line"))
      (is (.contains out-str "=== Bucket Meta ==="))
      (is (.contains out-str "alice"))
      (is (not (.contains out-str "An error line")))
      (is (not (.contains out-str "=== Bucket Value ===")))
      (is (empty? (file-names)))))
  (testing "text by default"
    (is (re-find #"INFO +:A log line"
                 (with-out-str (spouts/spill (failed-bucket-with-everything) :stdout [:logs])))))
  (testing "nothing at all"
    (is (= "" (with-out-str (is (= "value" (spouts/spill (failed-bucket-with-everything)
                                                         :stdout []))))))
    (is (empty? (file-names)))))

(deftest spill-file-test
  (testing ":file lists the parts written to files, nothing on stdout but their paths"
    (let [out-str (with-out-str
                    (spouts/spill (failed-bucket-with-everything) :stdout []
                                  :file {:parts [:logs :errors :meta] :path (in-temp "job")}))]
      (is (not (.contains out-str "A log line")))
      (is (not (.contains out-str "An error line")))
      (is (.contains out-str "Meta written to:"))
      (is (.contains out-str "Logs written to:"))
      (is (= #{"job-logs.jsonl" "job-errors.jsonl" "job-meta.edn"} (file-names)))
      (is (= "A log line" (-> (slurp (io/file th/test-temp-root "job-logs.jsonl"))
                              json/parse-string
                              (get "message"))))))
  (testing "a part in both lists goes to both"
    (let [out-str (with-out-str
                    (spouts/spill (bucket/grab 1 :meta {:m 1}) :stdout [:meta]
                                  :file {:parts [:meta] :path (in-temp "both")}))]
      (is (.contains out-str "=== Bucket Meta ==="))
      (is (contains? (file-names) "both-meta.edn")))))

(deftest spill-format-test
  (let [job (bucket/grab 1 :name "job"
                         :logs [(log-entry/make "hello")]
                         :errors [{:message "bad"}])]
    (testing "text files"
      (with-out-str (spouts/spill job :stdout [] :file {:parts [:logs :errors :value] :format :text :path (in-temp "job")}))
      (is (= #{"job-logs.log" "job-errors.log" "job-value.edn"} (file-names))))
    (testing "structured stdout"
      (let [printed (with-out-str (spouts/spill job :stdout {:parts [:logs :errors] :format :ecs}))
            [log-line error-line] (str/split-lines printed)]
        (is (= ["hello" "bad"] [(get (json/parse-string log-line) "message")
                                (get (json/parse-string error-line) "message")]))))
    (testing "unknown formats and destinations throw"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :format :xml"
                            (spouts/spill job :stdout {:format :xml})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :format :xml"
                            (spouts/spill job :file {:format :xml})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill :stdout: unknown option :path"
                            (spouts/spill job :stdout {:path (spouts/path)})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: unknown option :format"
                            (spouts/spill job :format :text))))))

(deftest destination
  (let [destination @#'spouts/destination]
    (is (= {:parts [:logs :errors :value] :format :text} (destination :stdout nil)))
    (is (= {:parts [:value] :format :text} (destination :stdout [:value])))
    (is (= {:parts [:logs :errors :value] :format :ecs} (destination :stdout {:format :ecs})))
    (is (= [] (:parts (destination :file nil))) "no files by default")
    (is (fn? (:path (destination :file nil))))))

(deftest path
  (let [job (bucket/grab 1 :name "job")
        at (java.time.Instant/parse "2026-12-17T10:00:00Z")
        info {:bucket job :part :logs :ext "jsonl" :time at}]
    (testing "./<timestamp>-<name>-<part>.<ext> by default"
      (is (re-matches #"\./\d{15}-job-logs\.jsonl" ((spouts/path) info))))
    (testing "the bucket's id without a name"
      (let [unnamed (bucket/grab 1)]
        (is (= (str "./" (:id unnamed) "-value.edn")
               ((spouts/path :timestamp? false) (assoc info :bucket unnamed :part :value :ext "edn"))))))
    (testing "each knob"
      (is (= "logs/nightly-logs.jsonl" ((spouts/path :dir "logs" :name "nightly" :timestamp? false) info))))
    (testing "checked"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spouts/path: unknown option :directory"
                            (spouts/path :directory "x")))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spouts/path: :timestamp\? must be true or false"
                            (spouts/path :timestamp? "no"))))))

(deftest spill-path-test
  (testing "a path function of its own"
    (with-out-str (spouts/spill (bucket/grab 1) :stdout []
                                :file {:parts [:value]
                                       :path (fn [{:keys [part ext]}] (str th/test-temp-root "/mine." (name part) "." ext))}))
    (is (= #{"mine.value.edn"} (file-names))))
  (testing "a path that isn't a function throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :file :path must be a path function"
                          (spouts/spill (bucket/grab 1) :file {:path "logs"})))))

(deftest spill-with-error-test
  (testing "errors print with logs, only when there are any"
    (let [ex (ex-info "Something went wrong" {:detail "bad data"})
          failed (bucket/grab "partial" :logs [(log-entry/make "Processing...")]
                              :errors [{:exception ex :message (ex-message ex)} {:message "Error context"}])
          out-str (with-out-str (is (= "partial" (spouts/spill failed))))]
      (is (.contains out-str "Processing..."))
      (is (.contains out-str "Something went wrong"))
      (is (.contains out-str "Error context"))))
  (testing "no errors, no error output or file"
    (with-out-str (spouts/spill (bucket/grab 1) :stdout [] :file {:parts [:logs :errors :value] :path (in-temp "ok")}))
    (is (= #{"ok-logs.jsonl" "ok-value.edn"} (file-names)))))

(deftest spill-other-keys-test
  (testing "any key of the bucket is a part"
    (let [out-str (with-out-str (spouts/spill (assoc (bucket/grab 1) :extra {:k 1}) :stdout [:extra]))]
      (is (.contains out-str "=== Bucket Extra ==="))
      (is (.contains out-str "{:k 1}"))))
  (testing "a part that is neither a key nor :bucket or :traces throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :stdout :valeu"
                          (spouts/spill (bucket/grab 1) :stdout [:valeu])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :file must be a vector of parts"
                          (spouts/spill (bucket/grab 1) :file :logs)))))

(deftest part-order
  (is (= [:id :name :logs :meta :errors :value :alpha :zeta :bucket :traces]
         (@#'spouts/part-order (assoc (bucket/grab 1) :zeta 1 :alpha 2)))))

(deftest spill-order-test
  (testing "parts print in a fixed order, whatever the list's"
    (let [out-str (with-out-str
                    (spouts/spill (bucket/grab 1 :name "n" :logs (log/log [] "a log") :meta {:m 1})
                                  :stdout [:value :meta :logs :name :id]))
          positions (map (fn [marker] (.indexOf out-str marker))
                         ["=== Bucket Id ===" "=== Bucket Name ===" "a log" "=== Bucket Meta ===" "=== Bucket Value ==="])]
      (is (every? (fn [position] (>= position 0)) positions))
      (is (apply < positions)))))

(deftest spill-bucket-part-test
  (testing ":bucket prints the whole bucket"
    (is (.contains (with-out-str (spouts/spill (bucket/grab 1 :name "whole") :stdout [:bucket]))
                   ":id"))))

(deftest spill-traces-test
  (testing ":traces writes the traces"
    (let [printed (with-out-str (spouts/spill (bucket/grab 1) :stdout [:traces]))]
      (is (contains? (json/parse-string printed) "resourceSpans"))))
  (testing "off by default"
    (is (not (str/includes? (with-out-str (spouts/spill (bucket/grab 1))) "resourceSpans")))))

(deftest spill-throw-on-nil-test
  (testing "a nil value is returned by default"
    (is (nil? (spouts/spill (bucket/grab nil) :stdout []))))
  (testing ":throw-on-nil? true throws on a nil value"
    (is (thrown-with-msg? Exception #"spill: the bucket's value is nil, but :throw-on-nil\? is true"
                          (spouts/spill (bucket/grab nil) :stdout [] :throw-on-nil? true)))))

(deftest spill-options-map-test
  (is (= 1 (spouts/spill (bucket/grab 1) {:stdout []}))))

(deftest check-spill-opts!
  (let [check-spill-opts! @#'spouts/check-spill-opts!
        job (bucket/grab 1)]
    (is (= {:stdout [:logs]} (check-spill-opts! job {:stdout [:logs]})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :stdout" (check-spill-opts! job {:stdot []})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :out" (check-spill-opts! job {:out :stdout})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :log-fn must be a function of the log entries"
                          (check-spill-opts! job {:log-fn "x"})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :error-fn must be a function of the error entries"
                          (check-spill-opts! job {:error-fn "x"})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :error-exit must be an exit status from 0 to 255"
                          (check-spill-opts! job {:error-exit :fail})))
    (is (= {:error-exit 1} (check-spill-opts! job {:error-exit 1})))))

(deftest spill-log-fn-test
  (let [job (bucket/grab 1 :logs [(log-entry/make "shown")
                                  (log-entry/make "hidden")
                                  (log-entry/make "shout")])
        log-fn (log/each (fn [entry]
                           (cond
                             (= "hidden" (:value entry)) nil
                             (= "shout" (:value entry)) (assoc entry :value "SHOUT")
                             :else entry)))]
    (testing "entries pass through it: nil leaves one out, a changed one is printed changed"
      (let [printed (with-out-str (spouts/spill job :stdout [:logs] :log-fn log-fn))]
        (is (str/includes? printed "shown"))
        (is (not (str/includes? printed "hidden")))
        (is (str/includes? printed "SHOUT"))))
    (testing "in every format"
      (let [printed (with-out-str (spouts/spill job :stdout {:parts [:logs] :format :json-lines} :log-fn log-fn))]
        (is (= ["shown" "SHOUT"] (map (fn [line] (get (json/parse-string line) "message")) (str/split-lines printed))))))
    (testing "the whole bucket keeps every entry"
      (let [printed (with-out-str (spouts/spill job :stdout [:bucket] :log-fn log-fn))]
        (is (str/includes? printed "hidden"))))
    (testing "it sees the whole log: (fn [entries] entries)"
      (let [printed (with-out-str (spouts/spill job :stdout [:logs] :log-fn (fn [entries] (take 1 entries))))]
        (is (str/includes? printed "shown"))
        (is (not (str/includes? printed "SHOUT")))))))

(deftest spill-renders-recorded-entries
  (let [traced (wrap/wrap inc 1)]
    (testing "the standard log function by default"
      (let [printed (with-out-str (spouts/spill traced :stdout [:logs]))]
        (is (str/includes? printed "--> clojure.core/inc"))
        (is (str/includes? printed "returning: 2"))))
    (testing "in the trace spans too"
      (let [printed (with-out-str (spouts/spill traced :stdout [:traces]))]
        (is (str/includes? printed "args: [1]"))))
    (testing "a log function built from the parts"
      (let [printed (with-out-str (spouts/spill traced :stdout [:logs]
                                                :log-fn (log/pipeline (log/without :args :return) log/render)))]
        (is (str/includes? printed "<-- clojure.core/inc"))
        (is (not (str/includes? printed "args:")))))))

(deftest spill-spacing-test
  (let [job (bucket/grab 1 :logs [{:depth 0 :time 0 :level :info :value "--> f"}
                                  {:depth 1 :time 0 :level :info :value "args: [1]"}])
        messages (fn [printed]
                   (->> printed
                        str/split-lines
                        (filter (fn [line] (str/includes? line " - INFO")))
                        (map (fn [line] (str/replace line #"^.* - INFO +:" "")))))]
    (testing "4 spaces per level by default"
      (is (= ["--> f" "    args: [1]"]
             (messages (with-out-str (spouts/spill job :stdout [:logs]))))))
    (testing "the standard log function's :spacing sets it"
      (is (= ["--> f" "  args: [1]"]
             (messages (with-out-str (spouts/spill job :stdout [:logs]
                                                   :log-fn (log/standard :spacing 2)))))))))

(deftest spill-error-fn-test
  (let [failed (bucket/grab nil :errors [(RuntimeException. "boom") {:kind :misuse :message "misused"}])
        cut (fn [printed] (second (re-find #"\.\.\. (\d+) more frames" printed)))]
    (testing "5 frames of each stack trace by default, the rest one line"
      (let [printed (with-out-str (spouts/spill failed :stdout [:errors]))
            all (with-out-str (spouts/spill failed :stdout [:errors]
                                            :error-fn (error/standard :max-frames :all)))]
        (is (some? (cut printed)))
        (is (nil? (cut all)) ":all prints every frame")
        (is (= (count (str/split-lines all))
               (+ (count (str/split-lines printed)) -1 (parse-long (cut printed))))
            "the frames cut are the ones :all prints beyond the five")))
    (testing "the standard error function's :max-frames"
      (is (some? (cut (with-out-str (spouts/spill failed :stdout [:errors]
                                                  :error-fn (error/standard :max-frames 1)))))))
    (testing "errors can be left out of what is printed"
      (let [printed (with-out-str (spouts/spill failed :stdout [:errors]
                                                :error-fn (error/pipeline (error/without :misuse) (error/standard))))]
        (is (str/includes? printed "boom"))
        (is (not (str/includes? printed "misused")))))
    (testing "in the traces too"
      (let [printed (with-out-str (spouts/spill failed :stdout [:traces]
                                                :error-fn (error/frames 1)))]
        (is (str/includes? printed "more frames"))))))
