(ns bucket.export.span-test
  "Tests of bucket.export.span, a bucket's traced calls as spans, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket.export.span :as span]
            [clojure.test :refer [deftest is testing]]))

(def ^:private ulid "01m9kq2cvy8ra9sjr6c9d7vw91")

(defn- entry
  "A log entry at `time` (millis), optionally marking a call."
  ([time value] {:depth 0 :time time :level :info :value value})
  ([time value call] (assoc (entry time value) :call call)))

(def ^:private logs
  "outer calls inner, which fails; then a line after both."
  [(entry 100 "before")
   (entry 110 "--> outer" {:event :enter :fn "outer"})
   (entry 120 "args: [1]")
   (entry 130 "--> inner" {:event :enter :fn "inner"})
   (entry 140 "inner printing")
   (entry 150 "<-- inner (outer)" {:event :exit :fn "inner" :error "ExceptionInfo: boom"})
   (entry 160 "<-- outer" {:event :exit :fn "outer" :error "ExceptionInfo: boom"})
   (entry 170 "after")])

(deftest crockford
  (testing "standard: the ULID alphabet, lowercase, without i, l, o, u"
    (is (= 32 (count @#'span/crockford)))
    (is (not-any? (set "ilou") @#'span/crockford))))

(deftest ulid?
  (testing "standard: 26 characters of Crockford's base 32, any case"
    (is (true? (@#'span/ulid? ulid)))
    (is (true? (@#'span/ulid? (.toUpperCase ulid)))))
  (testing "edge: anything else"
    (is (false? (@#'span/ulid? "not-a-ulid")))
    (is (false? (@#'span/ulid? nil)))))

(deftest ulid-hex
  (testing "standard: 128 bits as 32 hex digits"
    (is (= 32 (count (@#'span/ulid-hex ulid)))))
  (testing "edge: the smallest and the last digit"
    (is (= "00000000000000000000000000000000" (@#'span/ulid-hex "00000000000000000000000000")))
    (is (= "0000000000000000000000000000001f" (@#'span/ulid-hex "0000000000000000000000000z")))))

(deftest digest-hex
  (testing "standard: n bytes as 2n hex digits"
    (is (= 16 (count (@#'span/digest-hex 8 "x")))))
  (testing "standard: the same text, the same id"
    (is (= (@#'span/digest-hex 8 "x") (@#'span/digest-hex 8 "x")) "the same text, the same id"))
  (testing "edge: other text, another id"
    (is (not= (@#'span/digest-hex 8 "x") (@#'span/digest-hex 8 "y")))))

(deftest trace-id
  (testing "standard: a ULID is used as it is"
    (is (= (@#'span/ulid-hex ulid) (span/trace-id ulid)) "a ULID is used as it is"))
  (testing "edge: anything else is hashed"
    (is (= 32 (count (span/trace-id "my-id"))) "anything else is hashed")))

(deftest span-id
  (testing "standard: 16 hex digits, one per place in the trace"
    (is (= 16 (count (span/span-id "t" 3))))
    (is (not= (span/span-id "t" 3) (span/span-id "t" :root)))))

(deftest millis
  (testing "standard: millis as they are, an Instant as millis"
    (is (= 5 (@#'span/millis 5)))
    (is (= 5 (@#'span/millis (java.time.Instant/ofEpochMilli 5))))))

(deftest event-of
  (testing "standard: a call marker's event"
    (is (= :enter (@#'span/event-of (logs 1)))))
  (testing "edge: an ordinary entry has none"
    (is (nil? (@#'span/event-of (logs 0))))))

(def ^:private start
  {:root-id "root" :stack [] :spans {} :order [] :owners [] :root-events []})

(deftest current-span
  (testing "standard: the innermost open call"
    (is (= "a" (@#'span/current-span (assoc start :stack ["a"])))))
  (testing "edge: no open call: the root"
    (is (= "root" (@#'span/current-span start)))))

(deftest owned-by
  (testing "standard: the entry's span recorded"
    (is (= ["a"] (:owners (@#'span/owned-by start "a"))))))

(deftest enter
  (testing "standard: a span opened under the current one, the entry owned by it"
    (let [entered (@#'span/enter start "a" (logs 1))]
      (is (= {:span-id "a" :parent-id "root" :name "outer" :start 110 :events []} (get-in entered [:spans "a"])))
      (is (= ["a"] (:stack entered) (:order entered) (:owners entered))))))

(deftest open-call-named?
  (testing "standard: an open call of that name"
    (let [entered (@#'span/enter start "a" (logs 1))]
      (is (@#'span/open-call-named? entered "outer"))
      (is (not (@#'span/open-call-named? entered "inner"))))))

(deftest close-top
  (testing "standard: the innermost call closed, with its end and error"
    (let [closed (-> start
                     (@#'span/enter "a" (logs 1))
                     (@#'span/close-top 200 "bad"))]
      (is (= [] (:stack closed)))
      (is (= [200 "bad"] ((juxt :end :error) (get-in closed [:spans "a"])))))))

(deftest exit
  (testing "standard: the call named closed, its error kept"
    (let [exited (-> start
                     (@#'span/enter "a" (logs 1))
                     (@#'span/exit (logs 6)))]
      (is (= [160 "ExceptionInfo: boom"] ((juxt :end :error) (get-in exited [:spans "a"]))))))
  (testing "edge: a call left open inside the one exiting is closed with it"
    (let [exited (-> start
                     (@#'span/enter "a" (logs 1))
                     (@#'span/enter "b" (logs 3))
                     (@#'span/exit (logs 6)))]
      (is (= [] (:stack exited)))
      (is (= [160 nil] ((juxt :end :error) (get-in exited [:spans "b"]))))
      (is (= [160 "ExceptionInfo: boom"] ((juxt :end :error) (get-in exited [:spans "a"]))))
      (is (= "a" (peek (:owners exited))) "the <-- entry belongs to the call it ends"))))

(deftest add-event
  (testing "standard: outside any call, the root's"
    (is (= [{:time 100 :level :info :message "before"}] (:root-events (@#'span/add-event start (logs 0))))))
  (testing "standard: inside one, the innermost's"
    (let [inside (-> start
                     (@#'span/enter "a" (logs 1))
                     (@#'span/add-event (logs 2)))]
      (is (= ["args: [1]"] (map :message (get-in inside [:spans "a" :events]))))
      (is (= ["a" "a"] (:owners inside))))))

(deftest next-state
  (testing "standard: --> opens a span, other entries are events"
    (let [state (@#'span/next-state "t" start [1 (logs 1)])]
      (is (= ["outer"] (map :name (vals (:spans state)))))))
  (testing "edge: a <-- with no open call of that name is an ordinary event"
    (let [stray (entry 100 "<-- nobody" {:event :exit :fn "nobody"})]
      (is (= ["<-- nobody"] (map :message (:root-events (@#'span/next-state "t" start [0 stray]))))))))

(deftest close-all
  (testing "standard: every open call closed at the time given"
    (let [open (-> start
                   (@#'span/enter "a" (logs 1))
                   (@#'span/enter "b" (logs 3)))
          closed (@#'span/close-all open 300)]
      (is (= [] (:stack closed)))
      (is (= [300 300] (map (fn [id] (get-in closed [:spans id :end])) ["a" "b"]))))))

(deftest walk
  (let [{:keys [trace-id root calls owners]} (span/walk ulid "job" logs 0)
        [outer inner] calls]
    (testing "standard: the root covers the bucket, with the entries outside any call"
      (is (= (span/trace-id ulid) trace-id))
      (is (= ["job" 100 170] ((juxt :name :start :end) root)))
      (is (= ["before" "after"] (map :message (:events root)))))
    (testing "standard: the calls, nested, in the order they started"
      (is (= ["outer" (:span-id root) 110 160 "ExceptionInfo: boom"]
             ((juxt :name :parent-id :start :end :error) outer)))
      (is (= ["inner" (:span-id outer) 130 150] ((juxt :name :parent-id :start :end) inner)))
      (is (= ["args: [1]"] (map :message (:events outer))))
      (is (= ["inner printing"] (map :message (:events inner)))))
    (testing "standard: every entry knows its span"
      (is (= (map :span-id [root outer outer inner inner inner outer root]) owners))))
  (testing "standard: the same bucket gives the same ids"
    (is (= (span/walk ulid "job" logs 0) (span/walk ulid "job" logs 0))))
  (testing "edge: a bucket without logs is a root span at `now`"
    (let [{:keys [root calls]} (span/walk ulid nil [] 42)]
      (is (= ["bucket" 42 42] ((juxt :name :start :end) root)))
      (is (= [] calls))))
  (testing "edge: a call never closed ends with the last entry"
    (let [{:keys [calls]} (span/walk ulid nil (subvec logs 0 3) 0)]
      (is (= 120 (:end (first calls)))))))
