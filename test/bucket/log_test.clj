(ns bucket.log-test
  (:require [bucket.util.format :as format]
            [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.entry :as log-entry]
            [bucket.log.print :as log-print]
            [bucket.log.secret :as secret]
            [bucket.meta :as meta]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest testing is are use-fixtures]]
            [test-helpers :as th])
  (:import [java.time Instant]))

(use-fixtures :each th/clean-test-temp-fixture)

(deftest make-entry-test
  (testing "make-entry with different arities"
    (testing "single argument"
      (let [entry (log-entry/make "test message")]
        (is (= "test message" (:value entry)))
        (is (= :info (:level entry)))
        (is (= 0 (:depth entry)))
        (is (instance? Long (:time entry))
            "make-entry creates entry with message, default :info level, 0 depth, and timestamp")))

    (testing "message and level"
      (let [entry (log-entry/make "test message" :level :error)]
        (is (= "test message" (:value entry)))
        (is (= :error (:level entry)))
        (is (= 0 (:depth entry)))
        (is (instance? Long (:time entry))
            "make-entry creates entry with message, specified level, 0 depth, and timestamp")))

    (testing "message, level, and depth"
      (let [entry (log-entry/make "test message" :level :warning :depth 3)]
        (is (= "test message" (:value entry)))
        (is (= :warning (:level entry)))
        (is (= 3 (:depth entry)))
        (is (instance? Long (:time entry))
            "make-entry creates entry with message, level, depth, and timestamp")))))

(deftest likely-secret?-test
  (testing "exact matches"
    (are [input expected] (= expected (secret/likely-secret? input))
      "confidential" true
      "Confidential" true
      "CONFIDENTIAL" true
      "encrypted" true
      "hash" true
      "nonconfidential" false ; should not match as substring
      "confidence" false)) ; should not match as substring

  (testing "contains patterns"
    (are [input expected] (= expected (secret/likely-secret? input))
      ;; api
      "apikey" true
      "my_api_endpoint" true
      "API_GATEWAY" true

      ;; auth
      "auth_token" true
      "authorization" true
      "authenticate" true

      ;; cert
      "certificate" true
      "cert_file" true
      "SSL_CERT" true

      ;; cipher
      "cipher_text" true
      "ciphertext" true
      "decipher" true

      ;; cred
      "credentials" true
      "cred_store" true
      "my_creds" true

      ;; key
      "apikey" true
      "secret_key" true
      "keystore" true
      "KEY_VALUE" true

      ;; pass
      "password" true
      "pass123" true
      "bypass" true
      "passport" true

      ;; pw - should match only as whole word
      "pw" true
      "my pw" true
      "PW" true
      "pw-123" true ; pw is at word boundary (hyphen breaks word)
      "pwned" true ; 'pw' not at word boundary
      "pw_123" true

      ;; secret
      "secret_token" true
      "my_secret" true
      "SECRET_KEY" true
      "secretary" true ; contains 'secret'

      ;; sha
      "sha256" true
      "sha1_hash" true
      "SHA512" true

      ;; signature
      "signature_key" true
      "digital_signature" true
      "SIGNATURE" true

      ;; token
      "auth_token" true
      "bearer_token" true
      "TOKEN_VALUE" true))

  (testing "word boundary patterns - only match as complete words"
    (are [input expected] (= expected (secret/likely-secret? input))
      ;; pin
      "pin_code" true
      "spinning" false
      "PIN_NUMBER" true

      ;; sec - should match only as whole word
      "sec" true
      "SEC" true
      "my sec key" true
      "sec-value" true ; sec is at word boundary (hyphen breaks word)
      "second" false ; 'sec' not at word boundary
      "insecure" false ; 'sec' not at word boundary
      "section" false ; 'sec' not at word boundary
      "sec_value" true

      ;; sig - should match only as whole word
      "sig" true
      "SIG" true
      "my sig" true
      "sig-value" true ; sig is at word boundary (hyphen breaks word)
      "signal" false ; 'sig' not at word boundary
      "design" false)) ; 'sig' not at word boundary ; 'sig' not at word boundary (also caught by contains)

  (testing "compound patterns"
    (are [input expected] (= expected (secret/likely-secret? input))
      ;; api.*key patterns
      "apikey" true
      "api_key" true
      "api-key" true
      "API_KEY" true
      "api.key" true
      "api key" true

      ;; api.*val patterns
      "apival" true
      "api_val" true
      "api-val" true
      "API_VALUE" true
      "api.value" true

      ;; key.*val patterns
      "keyval" true
      "key_val" true
      "key-val" true
      "KEY_VALUE" true
      "key.value" true
      "key = val" true))

  (testing "URL with credentials"
    (are [input expected] (= expected (secret/likely-secret? input))
      "https://user:password@example.com" true
      "http://admin:secret@localhost:8080" true
      "https://user:pass123@api.example.com/path" true
      "https://example.com" false
      "http://example.com/path" false
      "user@example.com" false))

  (testing "safe strings that should not be detected"
    (are [input expected] (= expected (secret/likely-secret? input))
      "regular message" false
      "user@example.com" false
      "this is just text" false
      "processing data" false
      "hello world" false
      "count: 42" false
      "status: success" false
      ;; Word boundary edge cases - these should NOT match
      "design" false ; contains 'sig' but not at word boundary
      "second" false ; contains 'sec' but not at word boundary
      "insecure" false ; contains 'sec' but not at word boundary
      "signal" false))) ; contains 'sig' but not at word boundary

(deftest log-test
  (testing "log function with different arities"
    (let [initial-logs []]
      (testing "basic logging"
        (let [logs (log/log initial-logs "test message")]
          (is (= 1 (count logs)))
          (let [entry (first logs)]
            (is (= "test message" (:value entry)))
            (is (= :info (:level entry)))
            (is (= 0 (:depth entry))
                "log adds entry with message, default :info level, and 0 depth"))))

      (testing "logging with level"
        (let [logs (log/log initial-logs "error message" :level :error)]
          (is (= 1 (count logs)))
          (let [entry (first logs)]
            (is (= "error message" (:value entry)))
            (is (= :error (:level entry)))
            (is (= 0 (:depth entry))
                "log adds entry with message, specified level, and 0 depth"))))

      (testing "logging with level and depth"
        (let [logs (log/log initial-logs "indented message" :level :warning :depth 2)]
          (is (= 1 (count logs)))
          (let [entry (first logs)]
            (is (= "indented message" (:value entry)))
            (is (= :warning (:level entry)))
            (is (= 2 (:depth entry))
                "log adds entry with message, level, and depth"))))

      (testing "depth inheritance"
        (let [logs (-> initial-logs
                       (log/log "first message" :level :info :depth 3)
                       (log/log "second message"))]
          (is (= 2 (count logs)))
          (is (= 3 (:depth (first logs))))
          (is (= 3 (:depth (second logs)))
              "log inherits depth from previous entry")))

      (testing "password redaction"
        (let [logs (log/log initial-logs "password=secret123" :check-secrets? true)]
          (is (= 1 (count logs)))
          (let [entry (first logs)]
            (is (= "* log redacted *" (:value entry))
                "log redacts password-like content when redaction enabled"))))

      (testing "logging into a bucket sink"
        (let [initial-bucket (bucket/grab {:status :ok})
              updated-bucket (log/log initial-bucket "bucket message" :level :warning)
              logs (:logs updated-bucket)]
          (is (map? updated-bucket))
          (is (= {:status :ok} (:value updated-bucket)))
          (is (= 1 (count logs)))
          (is (= :warning (:level (first logs))))
          (is (= "bucket message" (:value (first logs)))
              "log appends entries to a bucket and returns the updated bucket"))))))

(deftest format-log-message-test
  (testing "log message formatting"
    (let [test-time (Instant/parse "2023-12-01T10:30:45Z")
          entry {:depth 2 :time test-time :level :info :value "test message"}
          formatted (format/log-text entry)]
      (is (str/includes? formatted "INFO"))
      (is (str/ends-with? formatted (str ":" (apply str (repeat 8 " ")) "test message"))
          "depth 2 at 4 spaces per level: 8 spaces")
      (is (str/ends-with? (format/log-text (assoc entry :indent 4)) ":    test message")
          "an :indent wins over the depth")
      (is (str/ends-with? (misusing (fn [] (format/log-text (dissoc entry :depth)))) ":test message")
          "no depth (not an entry bucket makes) counts as 0"))))

(deftest print-test
  (testing "printing logs to output stream"
    (let [logs [(log-entry/make "first message")
                (log-entry/make "second message" :level :error :depth 1)]
          result (with-out-str
                   (log/print logs :out :stdout))]
      (is (str/includes? result "first message"))
      (is (str/includes? result "second message"))
      (is (str/includes? result "INFO"))
      (is (str/includes? result "ERROR")
          "print outputs all log entries with their levels to stdout")))

  (testing "printing logs from a bucket sink"
    (let [bucket (-> (bucket/grab {:status :ok})
                     (log/log "bucket message" :level :warning)
                     (log/log "second message"))
          result (with-out-str
                   (log/print bucket :out :stdout))]
      (is (str/includes? result "bucket message"))
      (is (str/includes? result "second message"))
      (is (str/includes? result "WARNING"))
      (is (str/includes? result "INFO")
          "print accepts a bucket sink and prints its logs with levels"))))

(deftest filter-test
  (let [base-time (Instant/parse "2024-01-01T00:00:00Z")
        logs [(-> (log-entry/make "debug msg" :level :debug :depth 1)
                  (assoc :time (inst-ms base-time)))
              (-> (log-entry/make "info msg" :level :info :depth 3)
                  (assoc :time (inst-ms (.plusSeconds base-time 60))))
              (-> (log-entry/make "warning msg" :level :warning :depth 5)
                  (assoc :time (inst-ms (.plusSeconds base-time 120))))
              (-> (log-entry/make "error msg" :level :error :depth 2)
                  (assoc :time (inst-ms (.plusSeconds base-time 180))))
              (-> (log-entry/make "critical error" :level :critical :depth 6)
                  (assoc :time (inst-ms (.plusSeconds base-time 240))))]
        bucket (assoc (bucket/grab {:status :ok}) :logs logs)]
    (testing "no criteria keep every entry"
      (is (= logs (log/filter logs))))

    (testing "level filtering with :lte"
      (let [filtered (log/filter logs :level [:lte :debug])]
        (is (= 1 (count filtered)))
        (is (= "debug msg" (:value (first filtered))))))

    (testing "level filtering with :gte"
      (let [filtered (log/filter logs :level [:gte :warning])]
        (is (= 3 (count filtered)))
        (is (= [:warning :error :critical] (map :level filtered)))))

    (testing "level filtering with :eq"
      (let [filtered (log/filter logs :level [:eq :info])]
        (is (= 1 (count filtered)))
        (is (= :info (:level (first filtered))))))

    (testing "depth filtering"
      (let [filtered (log/filter logs :depth [:gte 4])]
        (is (= 2 (count filtered)))
        (is (= [:warning :critical] (map :level filtered))))
      (let [filtered (log/filter logs :depth [:lte 2])]
        (is (= 2 (count filtered)))
        (is (= [:debug :error] (map :level filtered)))))

    (testing "time filtering with millis value"
      (let [cutoff-ms (inst-ms (.plusSeconds base-time 120))
            filtered (log/filter logs :time [:gte cutoff-ms])]
        (is (= 3 (count filtered)))
        (is (= [:warning :error :critical] (map :level filtered)))))

    (testing "time filtering with Instant value"
      (let [cutoff-instant (.plusSeconds base-time 120)
            filtered (log/filter logs :time [:gte cutoff-instant])]
        (is (= 3 (count filtered)))
        (is (= [:warning :error :critical] (map :level filtered)))))

    (testing "value filtering with regex"
      (let [filtered (log/filter logs :value [:eq #"(?i:error)"])]
        (is (= 2 (count filtered)))
        (is (= [:error :critical] (map :level filtered))))
      (let [filtered (log/filter logs :value [:neq #"(?i:error)"])]
        (is (= 3 (count filtered)))
        (is (= [:debug :info :warning] (map :level filtered)))))

    (testing "bucket sink returns bucket"
      (let [filtered-bucket (log/filter bucket :level [:gte :info])
            filtered-logs (:logs filtered-bucket)]
        (is (map? filtered-bucket))
        (is (= {:status :ok} (:value filtered-bucket))
            "filtering preserves non-log bucket data")
        (is (= [:info :warning :error :critical] (map :level filtered-logs)))))

    (testing "several criteria must all hold"
      (is (= ["error msg"]
             (map :value (log/filter logs :level [:gte :warning] :depth [:lte 2])))))

    (testing "misuse throws"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: unknown option :levle"
                            (misusing (fn [] (log/filter logs :levle [:gte :info])))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: :level takes \[comparison target\]"
                            (misusing (fn [] (log/filter logs :level :warning)))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: invalid :value :gte"
                            (misusing (fn [] (log/filter logs :value [:gte "x"])))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: invalid :level :warn"
                            (misusing (fn [] (log/filter logs :level [:gte :warn]))))))))

(deftest convenience-functions-test
  (testing "debug function"
    (let [logs (log/debug [] "debug message")]
      (is (= 1 (count logs)))
      (is (= :debug (:level (first logs))))
      (is (= "debug message" (:value (first logs)))))

    (let [logs (log/debug [] "debug message" :depth 2)]
      (is (= 2 (:depth (first logs)))
          "debug creates log entry with :debug level and accepts depth parameter")))

  (testing "info function"
    (let [logs (log/info [] "info message")]
      (is (= 1 (count logs)))
      (is (= :info (:level (first logs))))
      (is (= "info message" (:value (first logs)))
          "info creates log entry with :info level")))

  (testing "warning function"
    (let [logs (log/warning [] "warning message")]
      (is (= 1 (count logs)))
      (is (= :warning (:level (first logs))))
      (is (= "warning message" (:value (first logs)))
          "warning creates log entry with :warning level")))

  (testing "error function"
    (let [logs (log/error [] "error message")]
      (is (= 1 (count logs)))
      (is (= :error (:level (first logs))))
      (is (= "error message" (:value (first logs)))
          "error creates log entry with :error level")))

  (testing "critical function"
    (let [logs (log/critical [] "critical message")]
      (is (= 1 (count logs)))
      (is (= :critical (:level (first logs))))
      (is (= "critical message" (:value (first logs)))
          "critical creates log entry with :critical level"))))

(deftest cli-integration-test
  (testing "logging behavior in CLI context"
    (testing "log accumulation across multiple operations"
      (let [logs (-> []
                     (log/info "Starting operation")
                     (log/debug "Processing step 1" :depth 2)
                     (log/debug "Processing step 2" :depth 2)
                     (log/warning "Minor issue detected" :depth 2)
                     (log/info "Operation completed"))]
        (is (= 5 (count logs)))
        (is (= :info (:level (first logs))))
        (is (= :info (:level (last logs))))
        (is (= 2 (:depth (nth logs 1))))
        (is (= 2 (:depth (nth logs 2))))
        (is (= 2 (:depth (nth logs 3)))
            "logs accumulate across operations with correct levels and depths")))

    (testing "log filtering for different verbosity levels"
      (let [logs [(log-entry/make "debug info" :level :debug)
                  (log-entry/make "general info" :level :info)
                  (log-entry/make "warning" :level :warning)
                  (log-entry/make "error occurred" :level :error)]
            info-and-above (log/filter logs :level [:gte :info])
            warning-and-above (log/filter logs :level [:gte :warning])]
        (is (= 3 (count info-and-above)))
        (is (= 2 (count warning-and-above))
            "filter enables different verbosity levels")))

    (testing "password redaction in CLI logging"
      (let [logs (-> []
                     (log/log "Starting authentication")
                     (log/log "api_key=secret123" :check-secrets? true)
                     (log/log "Authentication successful"))]
        (is (= 3 (count logs)))
        (is (= "* log redacted *" (:value (second logs)))
            "password redaction works in CLI logging workflow")))))

(deftest log-output-format-test
  (testing "CLI-compatible log output format"
    (let [entry (log-entry/make "CLI operation completed")
          printed-output (with-out-str
                           (log/print [entry] :out :stdout))]
      (is (str/includes? printed-output "INFO"))
      (is (str/includes? printed-output "CLI operation completed"))
      (is (str/includes? printed-output "\n")
          "printed log output includes level, message, and newline"))))

(deftest log-file-output-test
  (testing "print writes to file with :out :file"
    (let [logs [(log-entry/make "First log message")
                (log-entry/make "Second log message" :level :error :depth 1)]
          test-dir (str th/test-temp-root "/logs")]
      (log/print logs :out :file :dir test-dir :timestamp? false :name "test")
      (let [file (io/file (str test-dir "/test.log"))
            content (slurp file)]
        (is (.exists file))
        (is (str/includes? content "INFO"))
        (is (str/includes? content "First log message"))
        (is (str/includes? content "ERROR"))
        (is (str/includes? content "Second log message")
            "print writes all log entries with levels to file"))))

  (testing "print writes to file with timestamp"
    (let [logs [(log-entry/make "Timestamped log")]
          test-dir (str th/test-temp-root "/logs")]
      (log/print logs :out :file :dir test-dir :timestamp? true)
      (let [files (.listFiles (io/file test-dir))]
        (is (pos? (count files)))
        (is (str/ends-with? (.getName (first files)) ".log")
            "print creates timestamped log files"))))

  (testing "print with :out :both writes to file and stdout"
    (let [logs [(log-entry/make "Both output log" :level :warning)]
          test-dir (str th/test-temp-root "/logs")
          stdout-output (with-out-str
                          (log/print logs :out :both :dir test-dir :timestamp? false :name "both-test"))]
      (is (str/includes? stdout-output "WARNING"))
      (is (str/includes? stdout-output "Both output log"))
      (let [file (io/file (str test-dir "/both-test.log"))
            content (slurp file)]
        (is (.exists file))
        (is (str/includes? content "Both output log")
            "print with :out :both writes to both stdout and file"))))

  (testing "print writes to file"
    (let [meta (bucket/grab nil :meta {:bucket-name "test-bucket" :total-items 42})
          test-dir (str th/test-temp-root "/meta")]
      (meta/print meta :out :file :dir test-dir :timestamp? false :name "test")
      (let [file (io/file (str test-dir "/test-meta.edn"))
            content (slurp file)]
        (is (.exists file))
        (is (str/includes? content ":bucket-name"))
        (is (str/includes? content "test-bucket"))
        (is (str/includes? content ":total-items"))
        (is (str/includes? content "42")
            "print writes metadata to edn file"))))

  (testing "print with :out :both writes to file and stdout"
    (let [meta (bucket/grab nil :meta {:test-key "test-value"})
          test-dir (str th/test-temp-root "/meta")
          stdout-output (with-out-str
                          (meta/print meta :out :both :dir test-dir :timestamp? false :name "both"))]
      (is (str/includes? stdout-output ":test-key"))
      (is (str/includes? stdout-output "test-value"))
      (let [file (io/file (str test-dir "/both-meta.edn"))]
        (is (.exists file)
            "print with :out :both writes to both stdout and file")))))

(deftest log-text-multiline
  (testing "continuation lines of a multi-line message line up under its start"
    (let [text (format/log-text {:depth 1 :indent 2 :time (java.time.Instant/now) :level :info :value "a\nb"})
          [l1 l2] (clojure.string/split-lines text)]
      (is (clojure.string/ends-with? l1 ":  a"))
      (is (= (dec (count l1)) (clojure.string/index-of l2 "b"))))))

(deftest log-at-test
  (let [log-at @#'bucket.log/log-at]
    (testing "appends the message at the given level, with the other options"
      (let [[entry] (log-at :warning "log/warning" [] "careful" [:depth 2])]
        (is (= ["careful" :warning 2] ((juxt :value :level :depth) entry)))))
    (testing "the arguments must pair up"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/warning: options must come in key/value pairs"
                            (log-at :warning "log/warning" [] "m" [:depth]))))
    (testing ":level is not an option of the level helpers"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/warning: unknown option :level"
                            (log-at :warning "log/warning" [] "m" [:level :info]))))))

(deftest log-checks-options-test
  (testing "log and the level helpers reject unknown options"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/log: unknown option :check-secrets \(:check-secrets -> did you mean :check-secrets\?\?\)"
                          (misusing (fn [] (log/log [] "m" :check-secrets true)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/info: unknown option :levl"
                          (misusing (fn [] (log/info [] "m" :levl :debug))))))
  (testing ":check-secrets? redacts password-like messages"
    (is (= "* log redacted *" (:value (first (log/log [] "hunter2Secret!" :check-secrets? true)))))))

(deftest print-lines
  (let [logs [{:depth 0 :time 0 :level :info :value "hello"}]]
    (is (= [(format/log-text (first logs))] (log-print/lines logs :text)))
    (is (= 1 (count (log-print/lines logs :ecs))))
    (is (str/includes? (first (log-print/lines logs :json-lines)) "\"message\":\"hello\""))
    (is (not (str/includes? (first (log-print/lines [(assoc (first logs) :indent 2)] :json-lines)) "indent"))
        "the indent is only for text lines")))

(deftest print-spacing
  (let [logs [{:depth 0 :time 0 :level :info :value "--> f"}
              {:depth 1 :time 0 :level :info :value "args: [1]"}]
        message-of (fn [line] (str/replace line #"^.* - INFO +:" ""))]
    (testing "4 spaces per level by default"
      (is (= ["--> f" "    args: [1]"]
             (map message-of (str/split-lines (with-out-str (log/print logs :out :stdout)))))))
    (testing "the standard log function's :spacing sets it"
      (is (= ["--> f" "  args: [1]"]
             (map message-of (str/split-lines (with-out-str (log/print logs :out :stdout :log-fn (log/standard :spacing 2))))))))
    (testing ":spacing is no longer print's option"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :spacing"
                            (misusing (fn [] (log/print logs :out :stdout :spacing 2))))))))

(deftest print-extension
  (is (= "log" (@#'log-print/extension :text)))
  (is (= "jsonl" (@#'log-print/extension :otel))))

(deftest print-file-base
  (let [file-base @#'log-print/file-base]
    (is (= "job" (file-base "job" :text)))
    (is (= "job-logs" (file-base "job" :ecs)) "JSON lines may share a directory with the errors'")
    (is (nil? (file-base nil :ecs)))))

(deftest print-naming-file-text
  (let [file-text (fn [text log-format] ((:file-text (log-print/naming nil nil log-format)) text))]
    (is (= "a\nb" (file-text "a\nb" :text)))
    (is (= "{}\n{}\n" (file-text "{}\n{}" :json-lines)) "JSON lines end with a newline")
    (is (= "" (file-text "" :json-lines)) "no lines, no newline")))

(deftest print-format
  (testing ":format writes structured lines, files as .jsonl ending in a newline"
    (let [test-dir (str th/test-temp-root "/logs-json")
          job (bucket/grab 1 :name "job" :logs [{:depth 0 :time 0 :level :info :value "hello"}])
          stdout (with-out-str
                   (log/print job :out :both :dir test-dir :timestamp? false :name "job" :format :ecs))]
      (is (str/starts-with? stdout "{\"@timestamp\":"))
      (is (= stdout (slurp (io/file test-dir "job-logs.jsonl"))))))
  (testing "an unknown format throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/print: invalid :format :xml"
                          (misusing (fn [] (log/print [] :format :xml)))))))
