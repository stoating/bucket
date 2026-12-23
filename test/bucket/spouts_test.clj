(ns bucket.spouts-test
  "Tests of bucket.spouts, getting things out of a bucket, one deftest
   per function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.error :as error]
            [bucket.error.entry :as error-entry]
            [bucket.log :as log]
            [bucket.log.entry :as log-entry]
            [bucket.spouts :as spouts]
            [bucket.spouts.pour]
            [bucket.wrap :as wrap]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [schema-check :refer [misusing]]
            [test-helpers :as th])
  (:import [java.time Instant]))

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

(deftest path
  (let [job (bucket/grab 1 :name "job")
        at (java.time.Instant/parse "2026-12-17T10:00:00Z")
        info {:bucket job :part :logs :ext "jsonl" :time at}]
    (testing "standard: ./<timestamp>-<name>-<part>.<ext> by default"
      (is (re-matches #"\./\d{15}-job-logs\.jsonl" ((spouts/path) info))))
    (testing "edge: the bucket's id without a name"
      (let [unnamed (bucket/grab 1)]
        (is (= (str "./" (:id unnamed) "-value.edn")
               ((spouts/path :timestamp? false) (assoc info :bucket unnamed :part :value :ext "edn"))))))
    (testing "standard: each knob"
      (is (= "logs/nightly-logs.jsonl" ((spouts/path :dir "logs" :name "nightly" :timestamp? false) info))))
    (testing "edge: checked"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spouts/path: unknown option :directory"
                            (misusing (fn [] (spouts/path :directory "x")))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spouts/path: :timestamp\? must be true or false"
                            (misusing (fn [] (spouts/path :timestamp? "no"))))))))

(deftest default-parts
  (testing "standard: the logs, errors and value"
    (is (= [:logs :errors :value] spouts/default-parts))))

(defn- throw-for-warnings
  "A throw function for the tests: throws when the bucket logged a warning."
  [bucket]
  (when-let [warning (->> (:logs bucket)
                          (filter (fn [entry] (= :warning (:level entry))))
                          first)]
    (throw (ex-info (str "a step warned: " (:value warning)) {}))))

(deftest spill
  (testing "standard: by default the logs, errors and value, on stdout only; meta is off"
    (th/clean-test-temp!)
    (let [out-str (with-out-str
                    (is (= "value" (spouts/spill (failed-bucket-with-everything)))))]
      (is (.contains out-str "A log line"))
      (is (.contains out-str "An error line"))
      (is (.contains out-str "=== Bucket Value ==="))
      (is (not (.contains out-str "written to:")))
      (is (not (.contains out-str "alice")))
      (is (empty? (file-names)) "no files by default")))
  (testing "standard: files are JSON lines by default, once asked for"
    (th/clean-test-temp!)
    (with-out-str (spouts/spill (failed-bucket-with-everything)
                                :file {:parts [:logs :errors :value] :path (in-temp "job")}))
    (is (= #{"job-logs.jsonl" "job-errors.jsonl" "job-value.edn"} (file-names))))
  (testing "standard: :stdout lists the parts printed to stdout"
    (th/clean-test-temp!)
    (let [out-str (with-out-str
                    (spouts/spill (failed-bucket-with-everything) :stdout [:logs :meta]))]
      (is (.contains out-str "A log line"))
      (is (.contains out-str "=== Bucket Meta ==="))
      (is (.contains out-str "alice"))
      (is (not (.contains out-str "An error line")))
      (is (not (.contains out-str "=== Bucket Value ===")))
      (is (empty? (file-names)))))
  (testing "standard: text by default"
    (is (re-find #"INFO +:A log line"
                 (with-out-str (spouts/spill (failed-bucket-with-everything) :stdout [:logs])))))
  (testing "standard: :file lists the parts written to files, nothing on stdout but their paths"
    (th/clean-test-temp!)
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
  (testing "standard: a part in both lists goes to both"
    (th/clean-test-temp!)
    (let [out-str (with-out-str
                    (spouts/spill (bucket/grab 1 :meta {:m 1}) :stdout [:meta]
                                  :file {:parts [:meta] :path (in-temp "both")}))]
      (is (.contains out-str "=== Bucket Meta ==="))
      (is (contains? (file-names) "both-meta.edn"))))
  (let [job (bucket/grab 1 :name "job"
                         :logs [(log-entry/make "hello")]
                         :errors [{:message "bad"}])]
    (testing "standard: text files"
      (th/clean-test-temp!)
      (with-out-str (spouts/spill job :stdout [] :file {:parts [:logs :errors :value] :format :text :path (in-temp "job")}))
      (is (= #{"job-logs.log" "job-errors.log" "job-value.edn"} (file-names))))
    (testing "standard: structured stdout"
      (let [printed (with-out-str (spouts/spill job :stdout {:parts [:logs :errors] :format :ecs}))
            [log-line error-line] (str/split-lines printed)]
        (is (= ["hello" "bad"] [(get (json/parse-string log-line) "message")
                                (get (json/parse-string error-line) "message")]))))
    (testing "edge: unknown formats and destinations throw"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :format :xml"
                            (misusing (fn [] (spouts/spill job :stdout {:format :xml})))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :format :xml"
                            (misusing (fn [] (spouts/spill job :file {:format :xml})))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill :stdout: unknown option :path"
                            (spouts/spill job :stdout {:path (spouts/path)})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: unknown option :format"
                            (misusing (fn [] (spouts/spill job :format :text)))))))
  (testing "standard: a path function of its own"
    (th/clean-test-temp!)
    (with-out-str (spouts/spill (bucket/grab 1) :stdout []
                                :file {:parts [:value]
                                       :path (fn [{:keys [part ext]}] (str th/test-temp-root "/mine." (name part) "." ext))}))
    (is (= #{"mine.value.edn"} (file-names))))
  (testing "standard: errors print with logs, only when there are any"
    (let [ex (ex-info "Something went wrong" {:detail "bad data"})
          failed (bucket/grab "partial" :logs [(log-entry/make "Processing...")]
                              :errors [{:exception ex :message (ex-message ex)} {:message "Error context"}])
          out-str (with-out-str (is (= "partial" (spouts/spill failed))))]
      (is (.contains out-str "Processing..."))
      (is (.contains out-str "Something went wrong"))
      (is (.contains out-str "Error context"))))
  (testing "standard: any key of the bucket is a part"
    (let [out-str (with-out-str (spouts/spill (assoc (bucket/grab 1) :extra {:k 1}) :stdout [:extra]))]
      (is (.contains out-str "=== Bucket Extra ==="))
      (is (.contains out-str "{:k 1}"))))
  (testing "standard: parts print in a fixed order, whatever the list's"
    (let [out-str (with-out-str
                    (spouts/spill (bucket/grab 1 :name "n" :logs (log/log [] "a log") :meta {:m 1})
                                  :stdout [:value :meta :logs :name :id]))
          positions (map (fn [marker] (.indexOf out-str marker))
                         ["=== Bucket Id ===" "=== Bucket Name ===" "a log" "=== Bucket Meta ===" "=== Bucket Value ==="])]
      (is (every? (fn [position] (>= position 0)) positions))
      (is (apply < positions))))
  (testing "standard: :bucket prints the whole bucket"
    (is (.contains (with-out-str (spouts/spill (bucket/grab 1 :name "whole") :stdout [:bucket]))
                   ":id")))
  (testing "standard: :traces writes the traces"
    (let [printed (with-out-str (spouts/spill (bucket/grab 1) :stdout [:traces]))]
      (is (contains? (json/parse-string printed) "resourceSpans"))))
  (testing "standard: :throw-fn (throw-when :nil) throws on a nil value"
    (is (thrown-with-msg? Exception #"spill: the bucket's value is nil"
                          (spouts/spill (bucket/grab nil) :stdout [] :throw-fn (spouts/throw-when :nil)))))
  (testing "standard: :throw-fn (throw-when :error) throws for a failed bucket, after printing it"
    (let [failed (bucket/fail (bucket/grab 1) "the tag already exists")
          out (with-out-str
                (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: the bucket failed: the tag already exists"
                                      (spouts/spill failed :stdout [:errors] :throw-fn (spouts/throw-when :error)))))]
      (is (.contains out "the tag already exists"))))
  (testing "standard: :throw-fn (throw-when :error) gives the value of a bucket without errors"
    (is (= 1 (spouts/spill (bucket/grab 1) :stdout [] :throw-fn (spouts/throw-when :error)))))
  (testing "standard: by default nothing is thrown, for errors or a nil value"
    (is (nil? (spouts/spill (bucket/fail (bucket/grab nil) "boom") :stdout []))))
  (testing "standard: a throw function of your own throws for what it decides: here, a negative value"
    (let [no-overdraft (fn [bucket]
                         (when (neg? (:value bucket))
                           (throw (ex-info "overdrawn" {:balance (:value bucket)}))))
          thrown (try (spouts/spill (bucket/grab -5) :stdout [] :throw-fn no-overdraft)
                      (catch clojure.lang.ExceptionInfo e e))]
      (is (= "overdrawn" (ex-message thrown)))
      (is (= {:balance -5} (ex-data thrown)))
      (is (= 5 (spouts/spill (bucket/grab 5) :stdout [] :throw-fn no-overdraft)))))
  (testing "standard: a throw function given as a var, reading the logs: here, a warning"
    (let [b (-> (bucket/grab 1)
                (log/warning "retrying"))]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"a step warned: retrying"
                            (spouts/spill b :stdout [] :throw-fn #'throw-for-warnings)))
      (is (= 1 (spouts/spill (bucket/grab 1) :stdout [] :throw-fn #'throw-for-warnings)))))
  (testing "standard: the throw function gets the whole bucket, after everything is printed"
    (let [seen (atom nil)
          out (with-out-str
                (spouts/spill (-> (bucket/grab 1 :name "job") (log/info "working"))
                              :stdout [:logs]
                              :throw-fn (fn [bucket]
                                          (reset! seen bucket)
                                          (println "throw-fn ran"))))]
      (is (= "job" (:name @seen)))
      (is (= ["working"] (mapv :value (:logs @seen))))
      (is (< (str/index-of out "working") (str/index-of out "throw-fn ran")))))
  (testing "edge: what a throw function returns is ignored: spill gives the value"
    (is (= 1 (spouts/spill (bucket/grab 1) :stdout [] :throw-fn (constantly :ignored)))))
  (testing "edge: a throw function can throw for a bucket that throw-when would let through"
    (let [failed-quietly (assoc (bucket/grab 0) :meta {:status :rejected})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"rejected"
                            (spouts/spill failed-quietly :stdout []
                                          :throw-fn (fn [bucket]
                                                      (when (= :rejected (get-in bucket [:meta :status]))
                                                        (throw (ex-info "rejected" {})))))))
      (is (= 0 (spouts/spill failed-quietly :stdout [] :throw-fn (spouts/throw-when :error-or-nil))))))
  (testing "standard: options as one map"
    (is (= 1 (spouts/spill (bucket/grab 1) {:stdout []}))))
  (let [job (bucket/grab 1 :logs [(log-entry/make "shown")
                                  (log-entry/make "hidden")
                                  (log-entry/make "shout")])
        log-fn (log/each (fn [entry]
                           (cond
                             (= "hidden" (:value entry)) nil
                             (= "shout" (:value entry)) (assoc entry :value "SHOUT")
                             :else entry)))]
    (testing "standard: :log-fn: entries pass through it: nil leaves one out, a changed one is printed changed"
      (let [printed (with-out-str (spouts/spill job :stdout [:logs] :log-fn log-fn))]
        (is (str/includes? printed "shown"))
        (is (not (str/includes? printed "hidden")))
        (is (str/includes? printed "SHOUT"))))
    (testing "standard: :log-fn in every format"
      (let [printed (with-out-str (spouts/spill job :stdout {:parts [:logs] :format :json-lines} :log-fn log-fn))]
        (is (= ["shown" "SHOUT"] (map (fn [line] (get (json/parse-string line) "message")) (str/split-lines printed))))))
    (testing "edge: :log-fn: the whole bucket keeps every entry"
      (let [printed (with-out-str (spouts/spill job :stdout [:bucket] :log-fn log-fn))]
        (is (str/includes? printed "hidden"))))
    (testing "edge: :log-fn sees the whole log: (fn [entries] entries)"
      (let [printed (with-out-str (spouts/spill job :stdout [:logs] :log-fn (fn [entries] (take 1 entries))))]
        (is (str/includes? printed "shown"))
        (is (not (str/includes? printed "SHOUT"))))))
  (let [traced (wrap/wrap inc 1)]
    (testing "standard: recorded entries rendered by the standard log function"
      (let [printed (with-out-str (spouts/spill traced :stdout [:logs]))]
        (is (str/includes? printed "--> clojure.core/inc"))
        (is (str/includes? printed "returning: 2"))))
    (testing "standard: recorded entries in the trace spans too"
      (let [printed (with-out-str (spouts/spill traced :stdout [:traces]))]
        (is (str/includes? printed "args: [1]"))))
    (testing "standard: a log function built from the parts"
      (let [printed (with-out-str (spouts/spill traced :stdout [:logs]
                                                :log-fn (log/pipeline (log/without :args :return) log/render)))]
        (is (str/includes? printed "<-- clojure.core/inc"))
        (is (not (str/includes? printed "args:"))))))
  (let [job (bucket/grab 1 :logs [{:depth 0 :time 0 :level :info :value "--> f"}
                                  {:depth 1 :time 0 :level :info :value "args: [1]"}])
        messages (fn [printed]
                   (->> printed
                        str/split-lines
                        (filter (fn [line] (str/includes? line " - INFO")))
                        (map (fn [line] (str/replace line #"^.* - INFO +:" "")))))]
    (testing "standard: indented 4 spaces per level by default"
      (is (= ["--> f" "    args: [1]"]
             (messages (with-out-str (spouts/spill job :stdout [:logs]))))))
    (testing "standard: the standard log function's :spacing sets the indent"
      (is (= ["--> f" "  args: [1]"]
             (messages (with-out-str (spouts/spill job :stdout [:logs]
                                                   :log-fn (log/standard :spacing 2))))))))
  (let [failed (bucket/grab nil :errors [(RuntimeException. "boom") {:kind :misuse :message "misused"}])
        cut (fn [printed] (second (re-find #"\.\.\. (\d+) more frames" printed)))]
    (testing "standard: 5 frames of each stack trace by default, the rest one line"
      (let [printed (with-out-str (spouts/spill failed :stdout [:errors]))
            all (with-out-str (spouts/spill failed :stdout [:errors]
                                            :error-fn (error/standard :max-frames :all)))]
        (is (some? (cut printed)))
        (is (nil? (cut all)) ":all prints every frame")
        (is (= (count (str/split-lines all))
               (+ (count (str/split-lines printed)) -1 (parse-long (cut printed))))
            "the frames cut are the ones :all prints beyond the five")))
    (testing "standard: :error-fn, the standard error function's :max-frames"
      (is (some? (cut (with-out-str (spouts/spill failed :stdout [:errors]
                                                  :error-fn (error/standard :max-frames 1)))))))
    (testing "standard: :error-fn can leave errors out of what is printed"
      (let [printed (with-out-str (spouts/spill failed :stdout [:errors]
                                                :error-fn (error/pipeline (error/without :misuse) (error/standard))))]
        (is (str/includes? printed "boom"))
        (is (not (str/includes? printed "misused")))))
    (testing "edge: :error-fn applies in the traces too"
      (let [printed (with-out-str (spouts/spill failed :stdout [:traces]
                                                :error-fn (error/frames 1)))]
        (is (str/includes? printed "more frames")))))
  (testing "edge: nothing at all"
    (th/clean-test-temp!)
    (is (= "" (with-out-str (is (= "value" (spouts/spill (failed-bucket-with-everything)
                                                         :stdout []))))))
    (is (empty? (file-names))))
  (testing "edge: a path that isn't a function throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :file :path must be a path function"
                          (misusing (fn [] (spouts/spill (bucket/grab 1) :file {:path "logs"}))))))
  (testing "edge: no errors, no error output or file"
    (th/clean-test-temp!)
    (with-out-str (spouts/spill (bucket/grab 1) :stdout [] :file {:parts [:logs :errors :value] :path (in-temp "ok")}))
    (is (= #{"ok-logs.jsonl" "ok-value.edn"} (file-names))))
  (testing "edge: a part that is neither a key nor :bucket or :traces throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :stdout :valeu"
                          (spouts/spill (bucket/grab 1) :stdout [:valeu])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :file must be a vector of parts"
                          (misusing (fn [] (spouts/spill (bucket/grab 1) :file :logs))))))
  (testing "edge: :traces is off by default"
    (is (not (str/includes? (with-out-str (spouts/spill (bucket/grab 1))) "resourceSpans"))))
  (testing "edge: a nil value is returned by default"
    (is (nil? (spouts/spill (bucket/grab nil) :stdout []))))
  (testing "edge: every part hides a secret-named key's value and a password in a URL, keeping key names"
    (th/clean-test-temp!)
    (let [b (-> (bucket/grab {:password "V1"} :meta {:token "M1"}
                             :errors [(error-entry/invalid "bad" {:api-key "D1"})])
                (log/info {:password "L1"})
                (log/info "url https://u:P1@x.com"))
          out (with-out-str (spouts/spill b :stdout [:logs :errors :meta :value :bucket]))]
      (is (not (re-find #"V1|M1|D1|L1|P1" out)))
      (is (str/includes? out ":password <redacted>"))
      (is (str/includes? out ":token <redacted>"))
      (is (str/includes? out ":api-key <redacted>")))))

(deftest pour-in
  (testing "standard: :gather given as an options map"
    (let [ts (Instant/parse "2024-01-15T10:30:00Z")
          old-bucket (bucket/grab :old-value :logs [{:depth 0 :time ts :level :info :value "old"}])
          new-bucket (bucket/grab :new-value :logs [{:depth 0 :time ts :level :info :value "new"}])
          result (spouts/pour-in new-bucket old-bucket {:type :gather})]
      (is (= [:old-value :new-value] (:value result))
          "result should gather both old and new values by default")))
  (testing "standard: :gather gives [from to]"
    (let [old-bucket (bucket/grab 42)
          new-bucket (bucket/grab 99)
          result (spouts/pour-in new-bucket old-bucket :type :gather)]
      (is (= [42 99] (:value result))
          "gather should create vector [old new]")))
  (testing "standard: :drop the other way round"
    (let [old-bucket (bucket/grab :old-value)
          new-bucket (bucket/grab :new-value)
          result (spouts/pour-in old-bucket new-bucket :type :drop)]
      (is (= :old-value (:value result))
          "drop-new should use old bucket's result only")))
  (testing "standard: a function poured in is applied to the to-value (:auto)"
    (let [old-bucket (bucket/grab inc) ; old result is a function
          new-bucket (bucket/grab 42) ; new result is a value
          result (spouts/pour-in new-bucket old-bucket)]
      (is (= 43 (:value result))
          "should apply old function (inc) to new bucket's value (42)")))
  (testing "standard: :stir-in applies the from-value to the to-value"
    (let [old-bucket (bucket/grab (fn [x] (* x 2)))
          new-bucket (bucket/grab 10)
          result (spouts/pour-in new-bucket old-bucket :type :stir-in)]
      (is (= 20 (:value result))
          "should apply old function to new value")))
  (testing "standard: :stir-in with the function in the from-bucket"
    (let [old-bucket (bucket/grab 42) ; old result is a value
          new-bucket (bucket/grab inc) ; new result is a function
          result (spouts/pour-in old-bucket new-bucket :type :stir-in)]
      (is (= 43 (:value result))
          "should apply new function (inc) to old bucket's value (42)")))
  (testing "standard: :stir-in with a string function"
    (let [old-bucket (bucket/grab "hello")
          new-bucket (bucket/grab clojure.string/upper-case)
          result (spouts/pour-in old-bucket new-bucket :type :stir-in)]
      (is (= "HELLO" (:value result))
          "should apply new function to old value")))
  (testing "standard: the id comes from the to-bucket"
    (let [ts (Instant/parse "2024-01-15T10:30:00Z")
          old-bucket (bucket/grab :old :logs [{:depth 0 :time ts :level :info :value "old"}])
          new-bucket (bucket/grab :new :logs [{:depth 0 :time ts :level :info :value "new"}])
          result (spouts/pour-in new-bucket old-bucket {:type :gather})]
      (is (= (:id new-bucket) (:id result))
          "id should come from new bucket")
      (is (not= (:id old-bucket) (:id result))
          "id should not be from old bucket")))
  (testing "standard: name comes from new bucket by default"
    (let [old-bucket (bucket/grab :old :name "old-bucket")
          new-bucket (bucket/grab :new :name "new-bucket")
          result (spouts/pour-in new-bucket old-bucket {:type :gather})]
      (is (= "new-bucket" (:name result))
          "name should come from new bucket")))
  (testing "standard: name can be overridden with :name option"
    (let [old-bucket (bucket/grab :old :name "old-bucket")
          new-bucket (bucket/grab :new :name "new-bucket")
          result (spouts/pour-in new-bucket old-bucket :name "custom-bucket" :type :gather)]
      (is (= "custom-bucket" (:name result))
          "name should be the custom name provided")))
  (testing "standard: logs are combined and sorted by time (oldest to newest)"
    (let [ts1 (Instant/parse "2024-01-15T10:28:00Z")
          ts2 (Instant/parse "2024-01-15T10:29:00Z")
          ts3 (Instant/parse "2024-01-15T10:30:00Z")
          ts4 (Instant/parse "2024-01-15T10:31:00Z")
          old-bucket (bucket/grab :old
                                  :logs [{:depth 0 :time ts1 :level :info :value "first"}
                                         {:depth 1 :time ts3 :level :debug :value "third"}])
          new-bucket (bucket/grab :new
                                  :logs [{:depth 0 :time ts2 :level :info :value "second"}
                                         {:depth 2 :time ts4 :level :warning :value "fourth"}])
          result (spouts/pour-in new-bucket old-bucket {:type :gather :logs-fn log/chronological})]
      (is (= 4 (count (:logs result))))
      (is (= ["first" "second" "third" "fourth"]
             (mapv :value (:logs result)))
          "logs should be sorted by time in chronological order")))
  (testing "standard: log sorting preserves all log fields (depth, level, etc)"
    (let [ts1 (Instant/parse "2024-01-15T10:30:00Z")
          ts2 (Instant/parse "2024-01-15T10:29:00Z")
          old-bucket (bucket/grab :old :logs [{:depth 5 :time ts1 :level :error :value "later"}])
          new-bucket (bucket/grab :new :logs [{:depth 2 :time ts2 :level :debug :value "earlier"}])
          result (spouts/pour-in new-bucket old-bucket {:type :gather :logs-fn log/chronological})]
      (is (= [{:depth 2 :time ts2 :level :debug :value "earlier"}
              {:depth 5 :time ts1 :level :error :value "later" :bucket (:id old-bucket)}]
             (:logs result))
          "all log fields should be preserved during sorting")))
  (testing "standard: metadata is merged by default (new overrides old)"
    (let [old-bucket (bucket/grab :old :meta {:source :api :version 1 :user "alice"})
          new-bucket (bucket/grab :new :meta {:destination :db :version 2})
          result (spouts/pour-in new-bucket old-bucket {:type :gather})]
      (is (= {:source :api :version 2 :destination :db :user "alice"}
             (:meta result))
          "new bucket meta should override old bucket meta, but preserve unique keys")))
  (testing "standard: metadata is merged when :meta-fn is merge"
    (let [old-bucket (bucket/grab :old :meta {:a 1 :b 2 :c 3})
          new-bucket (bucket/grab :new :meta {:b 99 :d 4})
          result (spouts/pour-in new-bucket old-bucket :meta-fn merge :type :gather)]
      (is (= {:a 1 :b 99 :c 3 :d 4}
             (:meta result))
          "merge should combine both metas with new values taking precedence")))
  (testing "standard: snapshot creates :previous-buckets vector with first old bucket"
    (let [old-bucket (bucket/grab :old :meta {:source :api :version 1})
          new-bucket (bucket/grab :new :meta {:destination :db})
          old-id (:id old-bucket)
          result (spouts/pour-in new-bucket old-bucket :snapshot? true :type :gather)]
      (is (= {:destination :db
              :previous-buckets [{old-id {:source :api :version 1}}]}
             (:meta result))
          "snapshot should create :previous-buckets vector with old bucket metadata")))
  (testing "standard: snapshot appends to existing :previous-buckets vector"
    (let [first-old-id "bucket-001"
          old-bucket (bucket/grab :old :meta {:source :api :version 1})
          new-bucket (bucket/grab :new :meta {:destination :db :previous-buckets [{first-old-id {:original :data}}]})
          old-id (:id old-bucket)
          result (spouts/pour-in new-bucket old-bucket :snapshot? true :type :gather)]
      (is (= {:destination :db
              :previous-buckets [{first-old-id {:original :data}}
                                 {old-id {:source :api :version 1}}]}
             (:meta result))
          "snapshot should append to existing :previous-buckets vector")))
  (testing "standard: errors from both buckets are collected, older first, the poured-in ones tagged"
    (let [old-error (ex-info "old error" {})
          new-error (ex-info "new error" {})
          old-bucket (bucket/grab :old  :errors [{:exception old-error :message (ex-message old-error)} {:message "old msg"}])
          new-bucket (bucket/grab :new  :errors [{:exception new-error :message (ex-message new-error)} {:message "new msg"}])
          result (spouts/pour-in new-bucket old-bucket {:type :gather})]
      (is (= [{:kind :reported :exception old-error :message "old error" :bucket (:id old-bucket)}
              {:kind :reported :message "old msg" :bucket (:id old-bucket)}
              {:kind :reported :exception new-error :message "new error"}
              {:kind :reported :message "new msg"}]
             (:errors result)))
      (is (nil? (:value result)) "the values are not combined when a bucket failed")
      (is (= [{:kind :reported :message "new msg"}]
             (rest (:errors (spouts/pour-in new-bucket (bucket/grab :old) :errors-fn (fn [& es] (first (filter seq es))))))))))
  (testing "standard: :auto (the default) combines by type"
    (let [pour (fn [to from] (:value (spouts/pour-in (bucket/grab to) (bucket/grab from))))]
      (is (= 43 (pour 42 inc)) "a function is applied to the to-value")
      (is (= {:a 1 :b 3 :c 4} (pour {:b 3 :c 4} {:a 1 :b 2})) "maps merge, to wins")
      (is (= [1 2 3 4] (pour [3 4] [1 2])) "sequences concatenate, from first")
      (is (= #{1 2 3} (pour #{2 3} #{1 2})) "sets union")
      (is (= 5 (pour 5 nil)))
      (is (= 5 (pour nil 5)))
      (is (= [1 2] (pour 2 1)) "anything else gathers [from to]")
      (is (= [{:a 1} [2]] (pour [2] {:a 1})) "mismatched types gather")))
  (testing "standard: Pour can be extended for new types"
    (extend-protocol bucket.spouts.pour/Pour
      java.lang.String
      (pour-value [from to] (if (string? to) (str from " " to) [from to])))
    (is (= "hello world" (:value (spouts/pour-in (bucket/grab "world") (bucket/grab "hello"))))))
  (testing "standard: :type accepts a function of [from to]"
    (is (= 1 (:value (spouts/pour-in (bucket/grab 3) (bucket/grab 4) :type -)))))
  (let [base (bucket/grab 1 :logs (log/log [] "shared"))
        derived (bucket/pass base (fn [x] (bucket/grab (inc x) :logs (log/log [] "step"))))
        other (bucket/grab 0 :logs (log/log [] "other"))]
    (testing "standard: :concat (default) includes history shared with a derived bucket once"
      (is (= ["shared" "step"] (map :value (:logs (spouts/pour-in derived base))))))
    (testing "standard: poured-in logs record their origin; the to-bucket's own logs don't"
      (is (= [[(:id other) "other"] [nil "shared"]]
             (map (juxt :bucket :value) (:logs (spouts/pour-in base other))))))
    (testing "standard: other strategies"
      (is (= ["other"] (map :value (:logs (spouts/pour-in base other :logs-fn (fn [l & _] l))))))
      (is (= ["shared"] (map :value (:logs (spouts/pour-in base other :logs-fn (fn [& ls] (last ls)))))))
      (is (= [] (:logs (spouts/pour-in base other :logs-fn (constantly [])))))
      (is (= ["shared"] (map :value (:logs (spouts/pour-in base other :logs-fn (fn [& ls] (filterv (fn [x] (nil? (:bucket x))) (apply log/combine ls))))))))
      (is (= ["other"] (map :value (:logs (spouts/pour-in base other :logs-fn (fn [& ls] (filterv (fn [x] (= "other" (:value x))) (apply log/combine ls))))))))))
  (let [from (bucket/grab 1 :meta {:a 1})
        to (bucket/grab 2 :meta {:b 2})]
    (testing "standard: :meta-fn is called with from's meta, then to's"
      (is (= {:a 1} (:meta (spouts/pour-in to from :meta-fn (fn [from-meta _] from-meta)))))
      (is (= {:b 2} (:meta (spouts/pour-in to from :meta-fn (fn [_ to-meta] to-meta))))))
    (testing "edge: :snapshot? can't come with :meta-fn"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be combined with :meta-fn"
                            (spouts/pour-in to from :snapshot? true :meta-fn merge))))
    (testing "edge: a :meta-fn that is not a function throws"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"pour-in: :meta-fn must be a function of the metas, got :snapshot"
                            (spouts/pour-in to from :meta-fn :snapshot)))))
  (testing "edge: :drop keeps the to-bucket's value"
    (let [old-bucket (bucket/grab :old-value)
          new-bucket (bucket/grab :new-value)
          result (spouts/pour-in new-bucket old-bucket :type :drop)]
      (is (= :new-value (:value result))
          "drop-old should use new bucket's value only")))
  (testing "edge: :snapshot? when the from-bucket's meta is empty"
    (let [old-bucket (bucket/grab :old :meta {})
          new-bucket (bucket/grab :new :meta {:destination :db})
          old-id (:id old-bucket)
          result (spouts/pour-in new-bucket old-bucket :snapshot? true :type :gather)]
      (is (= {:destination :db
              :previous-buckets [{old-id {}}]}
             (:meta result))
          "snapshot should create entry for old meta even when empty")))
  (testing "edge: buckets with no logs"
    (let [old-bucket (bucket/grab :old)
          new-bucket (bucket/grab :new)
          result (spouts/pour-in new-bucket old-bucket {:type :gather})]
      (is (= [] (:logs result))
          "should handle empty logs gracefully")))
  (testing "edge: an exception while combining becomes an error"
    (let [res (spouts/pour-in (bucket/grab 1) (bucket/grab (fn [_] (throw (ex-info "nope" {})))))]
      (is (bucket/failed? res))
      (is (= "nope" (:message (first (:errors res)))))))
  (testing "edge: invalid pour types and options throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"invalid :type :drop-old"
                          (spouts/pour-in (bucket/grab 1) (bucket/grab 2) :type :drop-old)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :type"
                          (misusing (fn [] (spouts/pour-in (bucket/grab 1) (bucket/grab 2) :tpye :drop)))))))

(deftest drain-logs
  (testing "standard: extracts logs from bucket"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Test log"}
                {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "Debug info"}]
          bucket (bucket/grab "data" :logs logs)]
      (is (= logs (spouts/drain-logs bucket))
          "drain-logs extracts logs from bucket")))
  (testing "standard: extracts complex log structures"
    (let [logs [{:depth 0 :time 1000 :level :info :value "Start"}
                {:depth 1 :time 1500 :level :debug :value "Processing user 123"}
                {:depth 2 :time 1600 :level :warning :value "Cache miss"}
                {:depth 1 :time 1700 :level :info :value "Completed"}]
          bucket (bucket/grab {:status "success"} :logs logs)]
      (is (= 4 (count (spouts/drain-logs bucket))))
      (is (= :warning (:level (nth (spouts/drain-logs bucket) 2))))
      (is (= "Cache miss" (:value (nth (spouts/drain-logs bucket) 2)))
          "drain-logs extracts complex log structures with all fields")))
  (testing "edge: handles empty logs"
    (let [bucket (bucket/grab "data")]
      (is (= [] (spouts/drain-logs bucket))
          "drain-logs returns empty vector for bucket with no logs")))
  (testing "edge: nil logs (not a bucket)"
    (let [bucket {:value "data" :errors [] :logs nil}]
      (is (nil? (misusing (fn [] (spouts/drain-logs bucket))))
          "drain-logs returns nil when bucket logs is nil"))))

(deftest drain-errors
  (testing "standard: the error entries"
    (let [ex (ex-info "Test error" {:code 500})
          bucket (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "context"}])]
      (is (= [{:kind :reported :exception ex :message "Test error"} {:kind :reported :message "context"}]
             (spouts/drain-errors bucket)))))
  (testing "edge: a bucket with no errors has an empty vector"
    (is (= [] (spouts/drain-errors (bucket/grab "data")))))
  (testing "edge: maps are kept, nil becomes an empty entry"
    (is (= [{:kind :reported :message "m" :code 1} {:kind :reported}]
           (spouts/drain-errors (bucket/grab nil :errors [{:message "m" :code 1} nil]))))))

(deftest drain-value
  (testing "standard: extracts complex result from bucket"
    (let [result {:user-id 123 :name "Alice" :roles [:admin :user]}
          bucket (bucket/grab result)]
      (is (= result (spouts/drain-value bucket))
          "drain-result extracts complex result from bucket")))
  (testing "standard: extracts string result"
    (let [bucket (bucket/grab "hello world")]
      (is (= "hello world" (spouts/drain-value bucket))
          "drain-result extracts string result from bucket")))
  (testing "edge: handles nil result"
    (let [bucket (bucket/grab nil)]
      (is (nil? (spouts/drain-value bucket))
          "drain-result returns nil when bucket result is nil")))
  (testing "edge: extracts result from error bucket"
    (let [ex (ex-info "Error occurred" {})
          bucket (bucket/grab "partial-result" :errors [{:exception ex :message (ex-message ex)} {:message "context"}])]
      (is (= "partial-result" (spouts/drain-value bucket))
          "drain-result extracts partial result from error bucket"))))

(deftest drain-id
  (testing "standard: extracts id from bucket"
    (let [bucket (bucket/grab "data")
          id (:id bucket)]
      (is (= id (spouts/drain-id bucket))
          "drain-id extracts id from bucket")))
  (testing "standard: different buckets have different ids"
    (let [bucket1 (bucket/grab "data1")
          bucket2 (bucket/grab "data2")
          id1 (spouts/drain-id bucket1)
          id2 (spouts/drain-id bucket2)]
      (is (not= id1 id2)
          "drain-id returns different ids for different buckets")))
  (testing "standard: extracts custom id from bucket"
    (let [custom-id "custom-bucket-id-123"
          bucket (assoc (bucket/grab "data" :name "test") :id custom-id)]
      (is (= custom-id (spouts/drain-id bucket))
          "drain-id extracts custom id from bucket")))
  (testing "edge: a nil id (not a bucket)"
    (let [bucket {:value "data" :errors [] :id nil :name "test" :meta {}}]
      (is (nil? (misusing (fn [] (spouts/drain-id bucket))))
          "drain-id returns nil when bucket id is nil"))))

(deftest drain-name
  (testing "standard: extracts name from bucket"
    (let [bucket (bucket/grab "data")
          name (:name bucket)]
      (is (= name (spouts/drain-name bucket))
          "drain-name extracts name from bucket")))
  (testing "standard: extracts custom name from bucket"
    (let [custom-name "my-special-bucket"
          bucket (bucket/grab "data" :name custom-name)]
      (is (= custom-name (spouts/drain-name bucket))
          "drain-name extracts custom name from bucket")))
  (testing "edge: a bucket grabbed without a name has none"
    (let [bucket (bucket/grab "data")]
      (is (not (contains? bucket :name)))
      (is (nil? (spouts/drain-name bucket)))))
  (testing "edge: a nil name (not a bucket)"
    (let [bucket {:value "data" :errors [] :id "test-id" :name nil :meta {}}]
      (is (nil? (misusing (fn [] (spouts/drain-name bucket))))
          "drain-name returns nil when bucket name is nil"))))

(deftest drain-timestamp
  (testing "standard: extracts timestamp from bucket ULID"
    (let [before (.toEpochMilli (java.time.Instant/now))
          bucket (bucket/grab "data")
          timestamp (spouts/drain-timestamp bucket)
          after (.toEpochMilli (java.time.Instant/now))]
      (is (int? timestamp))
      (is (>= timestamp before))
      (is (<= timestamp after)
          "drain-timestamp extracts timestamp from bucket ULID within expected time range")))
  (testing "standard: different buckets created at different times have different timestamps"
    (let [bucket1 (bucket/grab "data1")
          ts1 (spouts/drain-timestamp bucket1)]
      (Thread/sleep 10)
      (let [bucket2 (bucket/grab "data2")
            ts2 (spouts/drain-timestamp bucket2)]
        (is (not= ts1 ts2))
        (is (< ts1 ts2)
            "timestamps from buckets created at different times are different and ordered"))))
  (testing "standard: timestamp can be extracted from ULID format"
    (let [bucket (bucket/grab "test-data")
          ulid-id (:id bucket)
          timestamp (spouts/drain-timestamp bucket)]
      (is (string? ulid-id))
      (is (= 26 (count ulid-id)))
      (is (int? timestamp))
      (let [now (.toEpochMilli (java.time.Instant/now))
            diff-ms (- now timestamp)]
        (is (< diff-ms 1000)
            "drain-timestamp extracts valid timestamp from 26-character ULID format")))))

(deftest drain-meta
  (testing "standard: extracts metadata from bucket"
    (let [meta-data {:user "alice" :timestamp 1234567890}
          bucket (bucket/grab "data" :name "test-bucket" :meta meta-data)]
      (is (= meta-data (spouts/drain-meta bucket))
          "drain-meta extracts metadata from bucket")))
  (testing "standard: extracts complex metadata structures"
    (let [meta-data {:user {:name "bob" :id 42}
                     :context {:environment "production" :region "us-east"}
                     :tags ["important" "critical"]
                     :version "1.2.3"}
          bucket (bucket/grab "data" :name "test-bucket" :meta meta-data)]
      (is (= meta-data (spouts/drain-meta bucket)))
      (is (= "bob" (get-in (spouts/drain-meta bucket) [:user :name])))
      (is (= "production" (get-in (spouts/drain-meta bucket) [:context :environment])))
      (is (= 2 (count (:tags (spouts/drain-meta bucket))))
          "drain-meta extracts complex nested metadata structures")))
  (testing "edge: handles empty metadata"
    (let [bucket (bucket/grab "data")]
      (is (= {} (spouts/drain-meta bucket))
          "drain-meta returns empty map for bucket with no metadata")))
  (testing "edge: nil meta (not a bucket)"
    (let [bucket {:value "data" :errors [] :id "test-id" :name "test-bucket" :meta nil}]
      (is (nil? (misusing (fn [] (spouts/drain-meta bucket))))
          "drain-meta returns nil when bucket metadata is nil"))))
