(ns bucket.spouts.extra-test
  "Tests of bucket.spouts.extra, the less common spouts, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.entry :as log-entry]
            [bucket.spouts.extra :as extra]
            [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [schema-check :refer [misusing]]
            [test-helpers :as th])
  (:import [java.time Instant]))

(use-fixtures :each th/clean-test-temp-fixture)

(deftest serialize-bucket
  (testing "standard: serializes to EDN format and prints to stdout"
    (let [logs [(log-entry/make "Test log" :level :info :depth 0)]
          bucket (bucket/grab "test-result" :logs logs :meta {:key "value"})
          out-str (with-out-str
                    (let [serialized (extra/serialize-bucket bucket :format :edn :out :stdout)]
                      (is (string? serialized))
                      (let [deserialized (edn/read-string serialized)]
                        (is (= (:id bucket) (:id deserialized)))
                        (is (= (:name bucket) (:name deserialized)))
                        (is (= (:value bucket) (:value deserialized)))
                        (is (= (:meta bucket) (:meta deserialized))))))]
      (is (.contains out-str "test-result")
          "serialize-bucket with EDN format produces valid EDN and prints to stdout")))
  (testing "standard: serializes to EDN and writes to file"
    (th/clean-test-temp!)
    (let [bucket (bucket/grab {:data "value"} :name "test-bucket")
          temp-dir th/test-temp-root
          out-str (with-out-str
                    (extra/serialize-bucket bucket
                                            :format :edn
                                            :out :file
                                            :dir temp-dir
                                            :name "test"))]
      (is (.contains out-str "Bucket serialized to:"))
      (let [edn-files (filter (fn [x] (.endsWith (.getName x) ".edn"))
                              (.listFiles (io/file temp-dir)))]
        (is (= 1 (count edn-files)))
        (let [file-contents (slurp (first edn-files))
              deserialized (edn/read-string file-contents)]
          (is (= (:id bucket) (:id deserialized)))
          (is (= (:value bucket) (:value deserialized)))
          (is (.contains (.getName (first edn-files)) "test.edn")
              "serialize-bucket writes EDN to file with correct name")))))
  (testing "standard: serializes to EDN and outputs to both stdout and file"
    (th/clean-test-temp!)
    (let [bucket (bucket/grab "both-output")
          temp-dir th/test-temp-root
          out-str (with-out-str
                    (extra/serialize-bucket bucket
                                            :format :edn
                                            :out :both
                                            :dir temp-dir
                                            :name "both"))]
      (is (.contains out-str "both-output"))
      (is (.contains out-str "Bucket serialized to:"))
      (let [edn-files (filter (fn [x] (.endsWith (.getName x) ".edn"))
                              (.listFiles (io/file temp-dir)))]
        (is (= 1 (count edn-files))
            "serialize-bucket with :both writes EDN to both stdout and file"))))
  (testing "standard: serializes to valid JSON format"
    (let [logs [(log-entry/make "JSON test" :level :info :depth 0)]
          bucket (bucket/grab {:user "alice"} :logs logs :meta {:version 1})
          out-str (with-out-str
                    (let [serialized (extra/serialize-bucket bucket :format :json :out :stdout)]
                      (is (string? serialized))
                      (let [parsed (json/parse-string serialized)]
                        (is (map? parsed))
                        (is (contains? parsed "id"))
                        (is (not (contains? parsed "name")) "unnamed buckets have no name")
                        (is (contains? parsed "value"))
                        (is (contains? parsed "logs"))
                        (is (contains? parsed "meta"))
                        (is (= [] (get parsed "errors")))
                        (is (= {"user" "alice"} (get parsed "value")))
                        (is (= {"version" 1} (get parsed "meta"))))))]
      (is (.contains out-str "alice")
          "serialize-bucket produces valid JSON")))
  (testing "standard: serializes bucket with Instant timestamps to JSON"
    (let [instant (Instant/parse "2024-01-15T10:30:00Z")
          logs [{:depth 0 :time instant :level :info :value "With instant"}]
          bucket (bucket/grab "data" :logs logs)
          serialized (extra/serialize-bucket bucket :format :json :out :none)
          parsed (json/parse-string serialized)]
      (is (vector? (get parsed "logs")))
      (is (string? (get-in parsed ["logs" 0 "time"])))
      (is (.contains (get-in parsed ["logs" 0 "time"]) "2024-01-15")
          "serialize-bucket converts Instant to string in JSON")))
  (testing "standard: serializes to JSON and writes to file"
    (th/clean-test-temp!)
    (let [bucket (bucket/grab [1 2 3] :name "json-bucket")
          temp-dir th/test-temp-root
          out-str (with-out-str
                    (extra/serialize-bucket bucket
                                            :format :json
                                            :out :file
                                            :dir temp-dir
                                            :name "test-json"))]
      (is (.contains out-str "Bucket serialized to:"))
      (let [json-files (filter (fn [x] (.endsWith (.getName x) ".json"))
                               (.listFiles (io/file temp-dir)))]
        (is (= 1 (count json-files)))
        (let [file-contents (slurp (first json-files))
              parsed (json/parse-string file-contents)]
          (is (= [1 2 3] (get parsed "value")))
          (is (.contains (.getName (first json-files)) "test-json.json")
              "serialize-bucket writes JSON to file with correct extension")))))
  (testing "standard: serializes to JSON and outputs to both stdout and file"
    (th/clean-test-temp!)
    (let [bucket (bucket/grab {:status "ok"})
          temp-dir th/test-temp-root
          out-str (with-out-str
                    (extra/serialize-bucket bucket
                                            :format :json
                                            :out :both
                                            :dir temp-dir
                                            :name "json-both"))]
      (is (.contains out-str "\"status\""))
      (is (.contains out-str "Bucket serialized to:"))
      (let [json-files (filter (fn [x] (.endsWith (.getName x) ".json"))
                               (.listFiles (io/file temp-dir)))]
        (is (= 1 (count json-files))
            "serialize-bucket with :both writes JSON to both stdout and file"))))
  (testing "standard: serializes bucket with complex nested value"
    (let [complex-value {:users [{:name "alice" :age 30}
                                 {:name "bob" :age 25}]
                         :metadata {:count 2 :tags ["admin" "user"]}}
          bucket (bucket/grab complex-value)
          json-serialized (extra/serialize-bucket bucket :format :json :out :none)
          edn-serialized (extra/serialize-bucket bucket :format :edn :out :none)
          json-parsed (json/parse-string json-serialized)
          edn-parsed (edn/read-string edn-serialized)]
      ;; JSON uses string keys, so we need to compare with the stringified version
      (is (= {"users" [{"name" "alice" "age" 30}
                       {"name" "bob" "age" 25}]
              "metadata" {"count" 2 "tags" ["admin" "user"]}}
             (get json-parsed "value")))
      (is (= complex-value (:value edn-parsed))
          "serialize-bucket handles complex nested data structures")))
  (testing "standard: defaults to EDN format, printed and written to a file"
    (th/clean-test-temp!)
    (let [bucket (bucket/grab "default-test")
          temp-dir th/test-temp-root
          out-str (with-out-str
                    (let [serialized (extra/serialize-bucket bucket :dir temp-dir)]
                      (is (string? serialized))
                      (let [deserialized (edn/read-string serialized)]
                        (is (= (:value bucket) (:value deserialized))))))]
      (is (.contains out-str "default-test"))
      (is (= 1 (count (.listFiles (io/file temp-dir)))))
      (is (.endsWith (.getName (first (.listFiles (io/file temp-dir)))) ".edn")
          "serialize-bucket defaults to EDN format and :out :both")))
  (testing "standard: includes timestamp in filename by default"
    (th/clean-test-temp!)
    (let [bucket (bucket/grab "timestamped")
          temp-dir th/test-temp-root
          _ (extra/serialize-bucket bucket
                                    :format :edn
                                    :out :file
                                    :dir temp-dir
                                    :name "test")
          files (.listFiles (io/file temp-dir))]
      (is (= 1 (count files)))
      (is (re-find #"\d{15}-test\.edn" (.getName (first files)))
          "serialize-bucket includes timestamp in filename by default")))
  (testing "standard: excludes timestamp when timestamp is false"
    (th/clean-test-temp!)
    (let [bucket (bucket/grab "no-timestamp")
          temp-dir th/test-temp-root
          _ (extra/serialize-bucket bucket
                                    :format :json
                                    :out :file
                                    :dir temp-dir
                                    :name "notimestamp"
                                    :timestamp? false)
          files (.listFiles (io/file temp-dir))]
      (is (= 1 (count files)))
      (is (= "notimestamp.json" (.getName (first files)))
          "serialize-bucket excludes timestamp when timestamp is false")))
  (testing "standard: EDN serialization roundtrip preserves bucket data"
    (let [logs [(log-entry/make "Log 1" :level :info :depth 0)
                (log-entry/make "Log 2" :level :warning :depth 4)]
          original (bucket/grab {:data "test"}
                                :logs logs
                                :meta {:version 1 :author "test"})
          serialized (extra/serialize-bucket original :format :edn :out :none)
          deserialized (edn/read-string serialized)]
      (is (= (:id original) (:id deserialized)))
      (is (= (:name original) (:name deserialized)))
      (is (= (:value original) (:value deserialized)))
      (is (= (:logs original) (:logs deserialized)))
      (is (= (:meta original) (:meta deserialized)))
      (is (= (:errors original) (:errors deserialized))
          "EDN roundtrip preserves all bucket data")))
  (testing "edge: serializes to EDN without any output"
    (th/clean-test-temp!)
    (let [bucket (bucket/grab "no-output")
          temp-dir th/test-temp-root
          out-str (with-out-str
                    (let [serialized (extra/serialize-bucket bucket
                                                             :format :edn
                                                             :out :none
                                                             :dir temp-dir)]
                      (is (string? serialized))
                      (is (.contains serialized "no-output"))))]
      (is (empty? out-str))
      (is (zero? (count (.listFiles (io/file temp-dir))))
          "serialize-bucket with :none produces no output")))
  (testing "edge: serializes bucket with error to JSON"
    (let [ex (ex-info "Test error" {:code 500})
          logs [(log-entry/make "Error occurred" :level :error :depth 0)]
          bucket (bucket/grab "partial-result" :logs logs :errors [{:exception ex :message (ex-message ex)} {:message "Error context"}])
          serialized (extra/serialize-bucket bucket :format :json :out :none)
          parsed (json/parse-string serialized)]
      (is (= 2 (count (get parsed "errors"))))
      (is (= "clojure.lang.ExceptionInfo" (get-in parsed ["errors" 0 "exception"])))
      (is (= "Test error" (get-in parsed ["errors" 0 "message"])))
      (is (.contains (get-in parsed ["errors" 0 "stacktrace"]) "Test error"))
      (is (= {"message" "Error context" "kind" "reported"} (get-in parsed ["errors" 1])))
      (is (= "partial-result" (get parsed "value"))
          "serialize-bucket handles errors in JSON format")))
  (testing "edge: serializes bucket with nil value"
    (let [bucket (bucket/grab nil :meta {:processed true})
          json-serialized (extra/serialize-bucket bucket :format :json :out :none)
          edn-serialized (extra/serialize-bucket bucket :format :edn :out :none)
          json-parsed (json/parse-string json-serialized)
          edn-parsed (edn/read-string edn-serialized)]
      (is (nil? (get json-parsed "value")))
      (is (nil? (:value edn-parsed)))
      (is (= {"processed" true} (get json-parsed "meta")))
      (is (= {:processed true} (:meta edn-parsed))
          "serialize-bucket handles nil values correctly")))
  (testing "edge: throws on unsupported format"
    (let [bucket (bucket/grab "data")]
      (is (thrown-with-msg? Exception #"serialize-bucket: invalid :format :xml"
                            (misusing (fn [] (extra/serialize-bucket bucket :format :xml))))
          "serialize-bucket throws exception for unsupported format")))
  (testing "edge: unknown options and an invalid :out throw"
    (let [bucket (bucket/grab "data")]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"serialize-bucket: unknown option :fromat"
                            (misusing (fn [] (extra/serialize-bucket bucket :fromat :json)))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"serialize-bucket: invalid :out :console"
                            (misusing (fn [] (extra/serialize-bucket bucket :out :console))))))))

(deftest summarize
  (testing "standard: summarizes successful bucket"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Test1"}
                {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "Test2"}]
          bucket (bucket/grab {:user "alice"} :logs logs)
          summary (extra/summarize bucket)]
      (is (= {:id (:id bucket)
              :meta (:meta bucket)
              :log-count 2
              :error-count 0
              :value-type :map}
             summary)
          "summarize extracts log count, error status, and value type for successful bucket")))
  (testing "standard: summarizes bucket with exception"
    (let [ex (ex-info "Test error" {})
          bucket (bucket/grab nil :errors [ex])
          summary (extra/summarize bucket)]
      (is (= {:id (:id bucket)
              :meta (:meta bucket)
              :log-count 0
              :error-count 1
              :value-type :nil}
             summary)
          "summarize counts errors and identifies nil values")))
  (testing "standard: summarizes bucket with message error"
    (let [bucket (bucket/grab nil :errors ["error message" "another"])
          summary (extra/summarize bucket)]
      (is (= {:id (:id bucket)
              :meta (:meta bucket)
              :log-count 0
              :error-count 2
              :value-type :nil}
             summary)
          "summarize counts every error entry")))
  (testing "standard: identifies different value types correctly"
    (is (= :string (:value-type (extra/summarize (bucket/grab "text")))))
    (is (= :number (:value-type (extra/summarize (bucket/grab 42)))))
    (is (= :boolean (:value-type (extra/summarize (bucket/grab true)))))
    (is (= :vector (:value-type (extra/summarize (bucket/grab [1 2 3])))))
    (is (= :seq (:value-type (extra/summarize (bucket/grab '(1 2 3)))))
        "summarize correctly identifies string, number, boolean, vector, and seq value types"))
  (testing "standard: :name appears in the summary only for named buckets"
    (is (not (contains? (extra/summarize (bucket/grab 1)) :name)))
    (is (= "job" (:name (extra/summarize (bucket/grab 1 :name "job"))))))
  (testing "edge: sets, keywords, symbols, insts and functions are named"
    (is (= [:set :keyword :symbol :inst :function]
           (map (fn [v] (:value-type (extra/summarize (bucket/grab v))))
                [#{1} :k 'sym (java.util.Date.) inc])))))

(deftest log-metrics
  (testing "standard: extracts metrics from bucket with logs"
    (let [logs [{:depth 0 :time 1000 :level :info :value "Start"}
                {:depth 1 :time 1500 :level :debug :value "Processing"}
                {:depth 0 :time 2000 :level :error :value "Failed"}]
          bucket (bucket/grab "data" :logs logs)
          metrics (extra/log-metrics bucket)]
      (is (= {:total-logs 3
              :log-levels {:info 1 :debug 1 :error 1}
              :first-timestamp 1000
              :last-timestamp 2000
              :time-span 1000}
             metrics)
          "log-metrics calculates total logs, level counts, and time span")))
  (testing "standard: correctly counts different log levels"
    (let [logs [{:depth 0 :time 1000 :level :info :value "Info 1"}
                {:depth 0 :time 1100 :level :info :value "Info 2"}
                {:depth 0 :time 1200 :level :warning :value "Warning"}
                {:depth 0 :time 1300 :level :error :value "Error"}
                {:depth 0 :time 1400 :level :debug :value "Debug"}]
          bucket (bucket/grab "result" :logs logs)
          metrics (extra/log-metrics bucket)]
      (is (= 5 (:total-logs metrics)))
      (is (= {:info 2 :warning 1 :error 1 :debug 1} (:log-levels metrics)))
      (is (= 400 (:time-span metrics))
          "log-metrics aggregates counts by level and calculates time span across multiple log levels")))
  (testing "edge: handles empty logs"
    (let [bucket (bucket/grab "data")
          metrics (extra/log-metrics bucket)]
      (is (= {:total-logs 0
              :log-levels {}
              :first-timestamp nil
              :last-timestamp nil
              :time-span nil}
             metrics)
          "log-metrics returns zero counts and nil timestamps for bucket with no logs")))
  (testing "edge: a single log entry has no time span"
    (let [logs [{:depth 0 :time 1000 :level :info :value "Only log"}]
          bucket (bucket/grab "data" :logs logs)
          metrics (extra/log-metrics bucket)]
      (is (= {:total-logs 1
              :log-levels {:info 1}
              :first-timestamp 1000
              :last-timestamp 1000
              :time-span nil}
             metrics)
          "log-metrics returns nil time-span for single log entry")))
  (testing "edge: Instant, Date and Integer times all give millis and a span"
    (let [b (bucket/grab 1 :logs [{:depth 0 :time (java.time.Instant/ofEpochMilli 1000) :level :info :value "a"}
                                  {:depth 0 :time (java.util.Date. 1500) :level :info :value "b"}
                                  {:depth 0 :time (int 3000) :level :info :value "c"}])
          metrics (extra/log-metrics b)]
      (is (= [1000 3000 2000] ((juxt :first-timestamp :last-timestamp :time-span) metrics))))))

(deftest collect-errors
  (testing "standard: collects every error entry, tagged with the bucket it came from"
    (let [ex1 (ex-info "Error 1" {})
          ex2 (ex-info "Error 2" {})
          b1 (bucket/grab nil :errors [{:exception ex1 :message (ex-message ex1)} {:message "context1"}])
          b2 (bucket/grab nil :errors [{:message "message-only"}])
          b3 (bucket/grab nil :errors [ex2])
          errors (extra/collect-errors [(bucket/grab "success") b1 b2 (bucket/grab "ok") b3])]
      (is (= [{:kind :reported :exception ex1 :message "Error 1" :bucket (:id b1)}
              {:kind :reported :message "context1" :bucket (:id b1)}
              {:kind :reported :message "message-only" :bucket (:id b2)}
              {:kind :reported :exception ex2 :message "Error 2" :bucket (:id b3)}]
             errors))))
  (testing "edge: entries that already record a :bucket keep it"
    (let [inner (bucket/grab nil :errors [{:message "inner"}])
          g (bucket/gather [inner])
          errors (extra/collect-errors [g])]
      (is (= [(:id inner)] (map :bucket errors)))))
  (testing "edge: handles buckets with no errors"
    (is (= [] (extra/collect-errors [(bucket/grab "success1") (bucket/grab {:status "ok"})]))))
  (testing "edge: handles empty bucket sequence"
    (is (= [] (extra/collect-errors []))))
  (testing "edge: an error with no details still counts"
    (let [b (bucket/grab nil :errors [nil])]
      (is (= [{:kind :reported :bucket (:id b)}] (extra/collect-errors [b]))))))

(deftest collect-logs
  (testing "standard: collects every log entry in bucket order, tagged with its bucket"
    (let [b1 (bucket/grab 1 :logs (-> []
                                      (log/log "one")
                                      (log/log "two" :depth 2)))
          b2 (bucket/grab 2)
          b3 (bucket/grab 3 :logs (log/log [] "three" :level :warning))
          logs (extra/collect-logs [b1 b2 b3])]
      (is (= [["one" (:id b1)] ["two" (:id b1)] ["three" (:id b3)]]
             (map (juxt :value :bucket) logs)))
      (is (= [0 2 0] (map :depth logs)) "entries keep their other keys")
      (is (= :warning (:level (last logs))))))
  (testing "standard: collect entries"
    (let [collect-entries @#'bucket.spouts.extra/collect-entries
          b1 (bucket/grab nil :errors ["e1"] :logs (log/log [] "l1"))
          b2 (bucket/grab nil :errors [{:message "e2" :bucket "elsewhere"}])]
      (is (= [["e1" (:id b1)] ["e2" "elsewhere"]]
             (map (juxt :message :bucket) (collect-entries :errors [b1 b2]))))
      (is (= [["l1" (:id b1)]]
             (map (juxt :value :bucket) (collect-entries :logs [b1 b2]))))))
  (testing "edge: entries that already record a :bucket keep it"
    (let [inner (bucket/grab 1 :logs (log/log [] "inner"))
          gathered (bucket/gather [inner])]
      (is (= [(:id inner)] (map :bucket (extra/collect-logs [gathered]))))))
  (testing "edge: no logs"
    (is (= [] (extra/collect-logs [(bucket/grab 1) (bucket/grab 2)])))))

(deftest collect-entries
  (testing "standard: every entry of the kind, tagged with its bucket"
    (let [a (bucket/grab 1 :errors ["x"])]
      (is (= [{:kind :reported :message "x" :bucket (:id a)}]
             (@#'extra/collect-entries :errors [a])))))
  (testing "edge: no buckets"
    (is (= [] (@#'extra/collect-entries :logs [])))))
