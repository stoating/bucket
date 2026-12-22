(ns bucket.log-test
  "Tests of bucket.log, the public front door for logs, one deftest per
   function: the standard calls a user writes first, then the edge cases.
   The parts behind it are tested in test/bucket/log/."
  (:refer-clojure :exclude [filter print])
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.spouts]
            [bucket.util.format :as format]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [schema-check :refer [misusing]]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(defn- entry
  "A log entry at `time` millis: :info at depth 0, with more keys from `m`."
  ([value] (entry value {}))
  ([value m] (merge {:depth 0 :time 0 :level :info :value value} m)))

(def ^:private call
  "The entries of a call of f returning to g, as wrap records them."
  [{:kind :enter :fn "f" :depth 0 :time 0 :level :info :value nil}
   {:kind :args :fn "f" :depth 1 :time 0 :level :info :value [1 (vec (range 10))]}
   {:kind :return :fn "f" :depth 1 :time 0 :level :info :value {:a 1} :passed? true}
   {:kind :exit :fn "f" :caller "g" :depth 0 :time 0 :level :info :value nil}])

(defn- messages [entries] (mapv :value entries))

(defn- printed-messages
  "The messages of the text lines `printed`, without the time and level."
  [printed]
  (map (fn [line] (str/replace line #"^.* - \w+ *:" "")) (str/split-lines printed)))

(deftest log
  (testing "standard: appends an :info entry to a log vector"
    (let [[logged] (log/log [] "hello")]
      (is (= {:depth 0 :level :info :value "hello"} (dissoc logged :time)))))
  (testing "standard: appends to a bucket's logs, keeping its value"
    (let [logged (log/log (bucket/grab {:status :ok}) "bucket message" :level :warning)]
      (is (= {:status :ok} (:value logged)))
      (is (= [[:warning "bucket message"]] (map (juxt :level :value) (:logs logged))))))
  (testing "standard: :level and :depth"
    (is (= [:warning 2] ((juxt :level :depth) (first (log/log [] "m" :level :warning :depth 2))))))
  (testing "standard: an entry without :depth takes the last entry's"
    (is (= [3 3] (map :depth (-> []
                                 (log/log "first" :depth 3)
                                 (log/log "second"))))))
  (testing "standard: :check-secrets? replaces a password-like message"
    (is (= ["Starting" "* log redacted *"]
           (messages (-> []
                         (log/log "Starting")
                         (log/log "api_key=secret123" :check-secrets? true))))))
  (testing "standard: :check-secrets? :lenient only replaces whole secret words"
    (is (= ["monkey business" "* log redacted *"]
           (messages (-> []
                         (log/log "monkey business" :check-secrets? :lenient)
                         (log/log "the password is hunter2" :check-secrets? :lenient))))))
  (testing "edge: without :check-secrets? the message is kept as it is"
    (is (= ["api_key=secret123"] (messages (log/log [] "api_key=secret123")))))
  (testing "edge: the message can be data"
    (is (= [{:order 7}] (messages (log/log [] {:order 7})))))
  (testing "edge: nil is an empty log vector"
    (is (= ["m"] (messages (log/log nil "m")))))
  (testing "edge: an unknown option throws with a suggestion"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/log: unknown option :check-secrets \(:check-secrets -> did you mean :check-secrets\?\?\)"
                          (misusing (fn [] (log/log [] "m" :check-secrets true))))))
  (testing "edge: an invalid :level, :depth or :check-secrets? throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/log: invalid :level java.lang.String"
                          (misusing (fn [] (log/log [] "m" :level "loud")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/log: :depth must be a whole number, got -3"
                          (misusing (fn [] (log/log [] "m" :depth -3)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/log: invalid :check-secrets\? :sometimes"
                          (misusing (fn [] (log/log [] "m" :check-secrets? :sometimes))))))
  (testing "edge: :check-secrets? on data redacts only what looks secret; text is replaced whole"
    (is (= [{:password secret/redacted :user "ann"} "* log redacted *"]
           (messages (-> []
                         (log/log {:password "pw" :user "ann"} :check-secrets? true)
                         (log/log "password=pw" :check-secrets? true)))))))

(deftest log-at
  (let [log-at @#'log/log-at]
    (testing "standard: appends the message at the given level, with the other options"
      (let [[logged] (log-at :warning "log/warning" [] "careful" [:depth 2])]
        (is (= ["careful" :warning 2] ((juxt :value :level :depth) logged)))))
    (testing "edge: the arguments must pair up"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/warning: options must come in key/value pairs"
                            (log-at :warning "log/warning" [] "m" [:depth]))))
    (testing "edge: :level is not an option of the level helpers"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/warning: unknown option :level"
                            (log-at :warning "log/warning" [] "m" [:level :info]))))))

(deftest debug
  (testing "standard: a :debug entry, with log's options but :level"
    (is (= [[:debug "d" 2]] (map (juxt :level :value :depth) (log/debug [] "d" :depth 2)))))
  (testing "edge: :level is refused"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/debug: unknown option :level"
                          (misusing (fn [] (log/debug [] "d" :level :info)))))))

(deftest info
  (testing "standard: an :info entry"
    (is (= [[:info "i"]] (map (juxt :level :value) (log/info [] "i")))))
  (testing "edge: an unknown option throws, naming info"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/info: unknown option :levl"
                          (misusing (fn [] (log/info [] "m" :levl :debug))))))
  (testing "edge: an invalid :depth throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/info: :depth must be a whole number"
                          (misusing (fn [] (log/info [] "m" :depth 1.5)))))))

(deftest warning
  (testing "standard: a :warning entry, on a bucket too"
    (is (= [[:warning "w"]] (map (juxt :level :value) (:logs (log/warning (bucket/grab 1) "w")))))))

(deftest error
  (testing "standard: an :error entry"
    (is (= [[:error "e"]] (map (juxt :level :value) (log/error [] "e")))))
  (testing "edge: logging an error doesn't fail a bucket: errors are another thing"
    (is (false? (bucket/failed? (log/error (bucket/grab 1) "e"))))))

(deftest critical
  (testing "standard: a :critical entry, with :check-secrets?"
    (is (= [[:critical "* log redacted *"]]
           (map (juxt :level :value) (log/critical [] "password=x" :check-secrets? true))))))

(deftest filter
  (let [logs [(entry "debug msg" {:level :debug :depth 1 :time 0})
              (entry "info msg" {:level :info :depth 3 :time 60000})
              (entry "warning msg" {:level :warning :depth 5 :time 120000})
              (entry "error msg" {:level :error :depth 2 :time 180000})
              (entry "critical error" {:level :critical :depth 6 :time 240000})]]
    (testing "standard: by level"
      (is (= ["warning msg" "error msg" "critical error"] (messages (log/filter logs :level [:gte :warning]))))
      (is (= ["debug msg"] (messages (log/filter logs :level [:lte :debug]))))
      (is (= ["info msg"] (messages (log/filter logs :level [:eq :info])))))
    (testing "standard: by depth"
      (is (= ["warning msg" "critical error"] (messages (log/filter logs :depth [:gte 4])))))
    (testing "standard: by time, millis or an Instant"
      (is (= ["warning msg" "error msg" "critical error"] (messages (log/filter logs :time [:gte 120000]))))
      (is (= ["debug msg" "info msg"] (messages (log/filter logs :time [:lte (java.time.Instant/ofEpochMilli 60000)])))))
    (testing "standard: by message, a regex"
      (is (= ["error msg" "critical error"] (messages (log/filter logs :value [:eq #"(?i)error"]))))
      (is (= ["debug msg" "info msg" "warning msg"] (messages (log/filter logs :value [:neq #"error"])))))
    (testing "standard: several criteria must all hold"
      (is (= ["error msg"] (messages (log/filter logs :level [:gte :warning] :depth [:lte 2])))))
    (testing "standard: a bucket gives a bucket, its value kept"
      (let [filtered (log/filter (bucket/grab {:status :ok} :logs logs) :level [:gte :error])]
        (is (= {:status :ok} (:value filtered)))
        (is (= ["error msg" "critical error"] (messages (:logs filtered))))))
    (testing "edge: no criteria keep every entry"
      (is (= logs (log/filter logs))))
    (testing "edge: nothing matching gives an empty vector"
      (is (= [] (log/filter logs :value [:eq "nothing like it"]))))
    (testing "edge: misuse throws before filtering"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: unknown option :levle"
                            (misusing (fn [] (log/filter logs :levle [:gte :info])))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: :level takes \[comparison target\]"
                            (misusing (fn [] (log/filter logs :level :warning)))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: invalid :value :gte"
                            (misusing (fn [] (log/filter logs :value [:gte "x"])))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: invalid :level :warn"
                            (misusing (fn [] (log/filter logs :level [:gte :warn]))))))))

(deftest combine
  (testing "standard: every vector's entries in order, history of a bucket derived from another once"
    (let [shared (entry "shared")
          a (entry "a" {:time 2})]
      (is (= ["shared" "a"] (messages (log/combine [shared] [shared a]))))
      (is (= ["shared" "a" "b"] (messages (log/combine [shared a] [(entry "b")]))))))
  (testing "standard: in use, what gather combines its buckets' logs with"
    (let [b1 (bucket/grab 1 :logs [(entry "one")])
          b2 (bucket/grab 2 :logs [(entry "two")])]
      (is (= ["one" "two"] (messages (:logs (bucket/gather [b1 b2] :logs-fn log/combine)))))))
  (testing "edge: none"
    (is (= [] (log/combine))))
  (testing "edge: buckets branched from one parent: its history once"
    (let [parent (log/info (bucket/grab 1) "shared")]
      (is (= ["shared" "a" "b"]
             (map :value (:logs (bucket/gather [(log/info parent "a") (log/info parent "b")]))))))))

(deftest chronological
  (testing "standard: combined, then sorted by :time"
    (is (= ["b" "a"] (messages (log/chronological [(entry "a" {:time 2})] [(entry "b" {:time 1})])))))
  (testing "standard: as gather's :logs-fn"
    (let [late (bucket/grab 1 :logs [(entry "late" {:time 9})])
          early (bucket/grab 2 :logs [(entry "early" {:time 1})])]
      (is (= ["early" "late"] (messages (:logs (bucket/gather [late early] :logs-fn log/chronological))))))))

(deftest print
  (let [logs [(entry "first message")
              (entry "second message" {:level :error :depth 1})]]
    (testing "standard: each entry as a text line on stdout: time, level, indented message"
      (let [printed (with-out-str (log/print logs :out :stdout))]
        (is (= ["first message" "    second message"] (printed-messages printed)))
        (is (= [(format/log-text (entry "first message"))] (take 1 (str/split-lines printed))))))
    (testing "standard: a bucket's logs, returning the bucket"
      (let [b (bucket/grab {:status :ok} :logs logs)]
        (is (= b (log/print b :out :none)))))
    (testing "standard: :out :file writes <name>.log"
      (let [dir (str th/test-temp-root "/logs")]
        (log/print logs :out :file :dir dir :timestamp? false :name "test")
        (is (= ["first message" "    second message"] (printed-messages (slurp (io/file dir "test.log")))))))
    (testing "standard: :out :both prints and writes the same lines"
      (let [dir (str th/test-temp-root "/both")
            printed (with-out-str (log/print logs :out :both :dir dir :timestamp? false :name "both"))]
        (is (= (str/trim printed) (slurp (io/file dir "both.log"))))))
    (testing "standard: :log-fn chooses what is printed"
      (is (= ["second message"]
             (printed-messages (with-out-str (log/print logs :out :stdout :log-fn (log/pipeline (log/only :level [:gte :error]) (log/indented 0))))))))
    (testing "standard: :format writes structured lines, files as .jsonl ending in a newline"
      (let [dir (str th/test-temp-root "/logs-json")
            job (bucket/grab 1 :name "job" :logs [(entry "hello")])
            stdout (with-out-str
                     (log/print job :out :both :dir dir :timestamp? false :name "job" :format :ecs))]
        (is (str/starts-with? stdout "{\"@timestamp\":"))
        (is (= stdout (slurp (io/file dir "job-logs.jsonl"))))))
    (testing "edge: a timestamped file by default"
      (let [dir (str th/test-temp-root "/stamped")]
        (log/print logs :out :file :dir dir)
        (is (re-matches #"\d{15}\.log" (.getName (first (.listFiles (io/file dir))))))))
    (testing "edge: a recorded call is printed through the standard log function"
      (is (= ["--> f" "    args: [1 [0 1 2 3 4 5 6 7 8 9]]" "    returning: (passing previous result)" "<-- f (g)"]
             (printed-messages (with-out-str (log/print call :out :stdout))))))
    (testing "edge: no logs print nothing"
      (is (= "" (with-out-str (log/print [] :out :stdout)))))
    (testing "edge: misuse throws: an unknown format, an option of the log function"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/print: invalid :format :xml"
                            (misusing (fn [] (log/print [] :format :xml)))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :spacing"
                            (misusing (fn [] (log/print logs :out :stdout :spacing 2)))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/print: :log-fn must be a function of the log entries"
                            (misusing (fn [] (log/print logs :out :stdout :log-fn :standard))))))))

(deftest standard
  (testing "standard: recorded entries as their lines, the note on a handed-up value"
    (is (= ["--> f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]" "returning: (passing previous result)" "<-- f (g)"]
           (messages ((log/standard) call)))))
  (testing "standard: :limits and :spacing"
    (is (= "args: [1 [0 1 ...+8]]" (second (messages ((log/standard :limits {:max-items 2}) call)))))
    (is (= [0 2] (map :indent (take 2 ((log/standard :spacing 2) call))))))
  (testing "standard: in use, spill's :log-fn"
    (is (re-find #"args: \[1 ...\+1\]"
                 (with-out-str (bucket.spouts/spill (bucket/grab 1 :logs call) :log-fn (log/standard :limits {:max-items 1}))))))
  (testing "edge: an unknown option throws when made"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/standard: unknown option :limit"
                          (misusing (fn [] (log/standard :limit {})))))))

(deftest pipeline
  (testing "standard: parts run left to right"
    (is (= ["--> f" "<-- f (g)"]
           (messages ((log/pipeline (log/without :args :return) log/render) call)))))
  (testing "edge: no parts: the entries unchanged"
    (is (= call ((log/pipeline) call)))))

(deftest each
  (testing "standard: change each entry"
    (is (= ["HELLO"] (messages ((log/each (fn [e] (update e :value str/upper-case))) [(entry "hello")])))))
  (testing "standard: nil leaves an entry out"
    (is (= ["keep"] (messages ((log/each (fn [e] (when (= "keep" (:value e)) e))) [(entry "keep") (entry "drop")]))))))

(deftest without
  (testing "standard: leaves out recorded entries of the kinds given"
    (is (= [:enter :exit] (map :kind ((log/without :args :return) call)))))
  (testing "edge: your own entries have no kind and are always kept"
    (is (= ["mine"] (messages ((log/without :enter :args :output :return :exit :skip) [(entry "mine")])))))
  (testing "edge: an unknown kind throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/without: invalid :kind :arg"
                          (misusing (fn [] (log/without :arg)))))))

(deftest only
  (testing "standard: keeps the entries meeting every criterion"
    (is (= ["w"] (messages ((log/only :level [:gte :warning]) [(entry "i") (entry "w" {:level :warning})])))))
  (testing "edge: after render, :value matches the printed text"
    (is (= ["--> f"] (messages ((log/pipeline log/render (log/only :value [:eq "^-->"])) call))))))

(deftest note-passed
  (testing "standard: a returning: line handing up a value gets the note"
    (is (= "(passing previous result)" (:note (nth (log/note-passed call) 2)))))
  (testing "edge: without it, render shows the value"
    (is (= "returning: {:a 1}" (nth (messages (log/render call)) 2)))))

(deftest limited
  (testing "standard: cut args: and returning: values; put it before render"
    (is (= "args: [1 [0 1 ...+8]]" (second (messages ((log/pipeline (log/limited {:max-items 2}) log/render) call))))))
  (testing "standard: one kind only"
    (is (= ["args: [1 ...+1]" "returning: {:a 1}"]
           (subvec (messages ((log/pipeline (log/limited :args {:max-items 1}) log/render) call)) 1 3))))
  (testing "edge: after render it has nothing left to cut"
    (is (= "args: [1 [0 1 2 3 4 5 6 7 8 9]]" (second (messages ((log/pipeline log/render (log/limited {:max-items 2})) call))))))
  (testing "edge: unknown limits throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/limited :limits: unknown option :max-itemz"
                          (log/limited {:max-itemz 2})))))

(deftest render
  (testing "standard: every recorded entry as its text line"
    (is (= ["--> f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]" "returning: {:a 1}" "<-- f (g)"]
           (messages (log/render call))))))

(deftest enter-line
  (is (= "--> f" (log/enter-line (first call)))))

(deftest exit-line
  (is (= "<-- f (g)" (log/exit-line (last call)))))

(deftest indented
  (testing "standard: spacing spaces per nesting level"
    (is (= [0 2 2 0] (map :indent ((log/indented 2) call)))))
  (testing "edge: a negative spacing throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/indented: :spacing must be a non-negative integer"
                          (misusing (fn [] (log/indented -1)))))))
