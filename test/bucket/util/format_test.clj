(ns bucket.util.format-test
  "Tests of bucket.util.format, text for log lines, file names and function
   names, one deftest per function: the standard calls first, then the edge
   cases. Naming from compiled classes is in format-jvm-test."
  (:require [bucket.util.format :as format]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- named-fn [x] x)

(defn- at
  "The time `millis` as log-text prints it, in this machine's zone."
  [millis]
  (.format format/date-text (java.time.Instant/ofEpochMilli millis)))

(deftest log-text
  (testing "standard: time, level padded to 8, then the message indented by depth"
    (is (= (str (at 0) " - INFO    :    hello")
           (format/log-text {:depth 1 :time 0 :level :info :value "hello"}))))
  (testing "standard: an Instant time is printed the same as its millis"
    (is (= (format/log-text {:depth 0 :time 0 :level :info :value "x"})
           (format/log-text {:depth 0 :time (java.time.Instant/ofEpochMilli 0) :level :info :value "x"}))))
  (testing "edge: continuation lines line up under the message, for \\n and \\r\\n"
    (let [prefix (str (at 0) " - CRITICAL: ")]
      (is (= (str prefix "x\n" (str/join (repeat (count prefix) " ")) "y")
             (format/log-text {:indent 1 :depth 3 :time 0 :level :critical :value "x\r\ny"})))))
  (testing "edge: :indent wins over depth; a nil message prints nothing after the colon"
    (is (= (str (at 0) " - WARNING :") (format/log-text {:depth 0 :time 0 :level :warning :value nil})))
    (is (str/ends-with? (format/log-text {:indent 0 :depth 5 :time 0 :level :info :value "x"}) ":x")))
  (testing "standard: a data message is pretty-printed, its lines under its start"
    (let [value (into (sorted-map) (map (fn [i] [(keyword (str "key-" i)) (vec (range 12))]) (range 3)))
          prefix (str (at 0) " - INFO    :")
          pad (str/join (repeat (count prefix) " "))]
      (is (= (str prefix "{:key-0 [0 1 2 3 4 5 6 7 8 9 10 11],\n"
                  pad " :key-1 [0 1 2 3 4 5 6 7 8 9 10 11],\n"
                  pad " :key-2 [0 1 2 3 4 5 6 7 8 9 10 11]}")
             (format/log-text {:depth 0 :time 0 :level :info :value value})))))
  (testing "edge: short data stays on one line; any other message is printed as its str"
    (is (str/ends-with? (format/log-text {:depth 0 :time 0 :level :info :value {:a 1}}) ":{:a 1}"))
    (is (str/ends-with? (format/log-text {:depth 0 :time 0 :level :info :value :done}) "::done")))
  (testing "edge: any integer or inst :time prints, as the same moment"
    (let [line (format/log-text {:depth 0 :time 0 :level :info :value "m"})]
      (is (= line (format/log-text {:depth 0 :time (int 0) :level :info :value "m"})))
      (is (= line (format/log-text {:depth 0 :time (java.util.Date. 0) :level :info :value "m"})))
      (is (= line (format/log-text {:depth 0 :time (java.time.Instant/ofEpochMilli 0) :level :info :value "m"}))))))

(deftest time->millis
  (testing "standard: an Instant or epoch millis as millis"
    (is (= 5 (format/time->millis (java.time.Instant/ofEpochMilli 5))))
    (is (= 5 (format/time->millis 5))))
  (testing "edge: any integer, any inst"
    (is (= 5 (format/time->millis (int 5))))
    (is (= 5 (format/time->millis (java.util.Date. 5))))))

(deftest time->instant
  (testing "standard: epoch millis as an Instant; an Instant as it is"
    (let [t (java.time.Instant/ofEpochMilli 5)]
      (is (= t (format/time->instant 5)))
      (is (identical? t (format/time->instant t)))))
  (testing "edge: a java.util.Date"
    (is (= (java.time.Instant/ofEpochMilli 5) (format/time->instant (java.util.Date. 5))))))

(deftest pretty-text
  (testing "standard: pretty-printed, ending in a newline"
    (is (= "{:a 1}\n" (format/pretty-text {:a 1}))))
  (testing "edge: long values break across lines"
    (is (str/includes? (format/pretty-text (vec (range 40))) "\n "))))

(deftest timestamp-text
  (testing "standard: yyMMddHHmmssSSS in this machine's zone"
    (is (re-matches #"\d{15}" (format/timestamp-text (java.time.Instant/now))))
    (is (= (.format format/file-date (java.time.Instant/ofEpochMilli 0))
           (format/timestamp-text (java.time.Instant/ofEpochMilli 0))))))

(deftest filename
  (testing "standard: name and extension"
    (is (= "job.edn" (format/filename "job" {:ext "edn"}))))
  (testing "standard: a timestamp first when asked"
    (is (re-matches #"\d{15}-job\.edn" (format/filename "job" {:timestamp? true :ext "edn"}))))
  (testing "edge: no name: named after its type, or only the timestamp"
    (is (= "meta.edn" (format/filename nil {:type "meta" :ext "edn"})))
    (is (re-matches #"\d{15}\.edn" (format/filename nil {:timestamp? true :type "meta" :ext "edn"}))))
  (testing "edge: no name, no type, no timestamp: \"bucket\", never only the extension"
    (is (= "bucket.edn" (format/filename nil {:ext "edn"})))))

(deftest java-method-name
  (let [java-method-name @#'format/java-method-name]
    (testing "standard: a method value's class piece, static or instance"
      (is (= "Math/abs" (java-method-name "invoke__Math_abs")))
      (is (= "String/.toUpperCase" (java-method-name "invoke__String__DOT_toUpperCase"))))
    (testing "edge: any other piece"
      (is (nil? (java-method-name "outer"))))))

(deftest generated-piece?
  (let [generated-piece? @#'format/generated-piece?]
    (testing "standard: eval followed by digits"
      (is (true? (generated-piece? "eval123"))))
    (testing "edge: names that only start like it"
      (is (false? (generated-piece? "outer")))
      (is (false? (generated-piece? "evaluate")))
      (is (false? (generated-piece? "eval"))))))

(deftest local-fn-name
  (let [local-fn-name @#'format/local-fn-name]
    (testing "standard: the innermost name"
      (is (= "my.ns/total" (local-fn-name "my.ns" ["total"]))))
    (testing "standard: an anonymous fn inside outer"
      (is (= "my.ns/outer/fn" (local-fn-name "my.ns" ["outer" "fn"]))))
    (testing "edge: an anonymous fn at the top, and nested anonymous fns"
      (is (= "my.ns/fn" (local-fn-name "my.ns" ["fn"])))
      (is (= "my.ns/outer/fn" (local-fn-name "my.ns" ["outer" "fn" "fn"]))))
    (testing "edge: names are demunged"
      (is (= "my.ns/a-b" (local-fn-name "my.ns" ["a_b"]))))))

(deftest interpreted?
  (let [interpreted? @#'format/interpreted?]
    (testing "standard: a function defined here is interpreted only in babashka"
      (is (= (some? (System/getProperty "babashka.version"))
             (interpreted? named-fn))))
    (testing "edge: clojure.core is compiled everywhere"
      (is (false? (interpreted? inc))))))

(deftest var-holding
  (let [var-holding @#'format/var-holding]
    (testing "standard: the var whose value is the function"
      (is (= #'bucket.util.format-test/named-fn (var-holding named-fn))))
    (testing "edge: no var holds an anonymous fn"
      (is (nil? (var-holding (fn [x] x)))))))

(deftest name-from-var
  (let [name-from-var @#'format/name-from-var]
    (testing "standard: ns/name of the var"
      (is (= "bucket.util.format-test/named-fn" (name-from-var named-fn))))
    (testing "edge: \"fn\" when no var holds it"
      (is (= "fn" (name-from-var (fn [x] x)))))))

(deftest fn-name
  (testing "standard: a var's function"
    (is (= "clojure.core/inc" (format/fn-name inc)))
    (is (= "bucket.util.format-test/named-fn" (format/fn-name named-fn))))
  (testing "standard: :name metadata wins"
    (is (= "custom" (format/fn-name (with-meta (fn [x] x) {:name "custom"})))))
  (testing "edge: a name that munges, like /"
    (is (= "clojure.core//" (format/fn-name /))))
  (testing "edge: :name metadata that isn't a string is made one"
    (is (= "my-sym" (format/fn-name (with-meta (fn [x] x) {:name 'my-sym}))))))
