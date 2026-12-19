(ns bucket.wrap.trace-test
  (:require [bucket :as bucket]
            [bucket.util.format :as format]
            [bucket.record]
            [bucket.wrap.recorder :as recorder]
            [bucket.wrap.trace :as trace]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [bucket.log :as log]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [test-helpers :refer [printed-logs]]))

(defn total [xs] (reduce + xs))
(defn report [xs] (str "total=" (total xs)))
(defn fact [n] (if (<= n 1) 1 (* n (fact (dec n)))))
(defn risky [x] (if (neg? x) (throw (ex-info "negative" {:x x})) x))
(defn safe [x] (try (risky x) (catch Exception _ 0)))
(defn chatty [x] (println "working on" x) x)
(defn parallel [xss] (doall (pmap total xss)))
(defn login [cfg] (:user cfg))
(defmacro a-macro [x] x)
(defn pair [x] [x x])
(defn hand-pair [x] (pair x))
(defn pair-size [x] (count (hand-pair x)))
(defn after-a-throw [x] (let [made (pair x)] (safe -1) made))
(defn viewed-pair {:bucket/show-return count} [x] [x x])
(defn checked [x] (log/info (bucket/grab x) (str "checked " x)))
(defn refused [x] (bucket/grab nil :errors [(str "refused " x)]))
(defn noted [b] (log/info b "noted"))

(use-fixtures :each (fn [t] (try (t) (finally (trace/untrace!)))))

(defn- lines
  "The depth and printed message of each of the bucket's log entries."
  [b]
  (mapv (juxt :depth :value) (printed-logs b)))

(deftest traced-functions-keep-their-contract
  (bucket/trace! #'total #'report)
  (testing "outside fill, nothing changes"
    (is (= "total=6" (report [1 2 3])))
    (is (= 6 (total [1 2 3]))))
  (testing "inside fill, the calls are recorded and the value is the function's"
    (let [b (bucket/fill (fn [] (report [1 2 3])))]
      (is (bucket/bucket? b))
      (is (= "total=6" (:value b)))
      (is (= [[0 "--> bucket.wrap.trace-test/report"]
              [1 "args: [[1 2 3]]"]
              [1 "--> bucket.wrap.trace-test/total"]
              [2 "args: [[1 2 3]]"]
              [2 "returning: 6"]
              [1 "<-- bucket.wrap.trace-test/total (bucket.wrap.trace-test/report)"]
              [1 "returning: \"total=6\""]
              [0 "<-- bucket.wrap.trace-test/report"]]
             (lines b))))))

(deftest recursion-through-the-var-is-traced
  (bucket/trace! #'fact)
  (let [b (bucket/fill (fn [] (fact 3)))]
    (is (= 6 (:value b)))
    (is (= [0 1 2] (distinct (map first (filter (fn [x] (str/starts-with? (second x) "-->")) (lines b))))))))

(deftest exceptions
  (bucket/trace! #'risky #'safe)
  (testing "an exception caught by the code itself behaves as before, and the trace shows it"
    (let [b (bucket/fill (fn [] (safe -1)))]
      (is (= 0 (:value b)))
      (is (not (bucket/failed? b)))
      (is (some #{[2 "threw ExceptionInfo: negative"]} (lines b)))
      (is (some #{[1 "<-- bucket.wrap.trace-test/risky (bucket.wrap.trace-test/safe, threw)"]} (lines b))
          "the <-- line is at the call's depth; what was thrown is in its body")
      (is (some #{[1 "returning: 0"]} (lines b)))))
  (testing "an exception that escapes the body becomes the bucket's error, recorded once"
    (let [b (bucket/fill (fn [] (risky -1)))]
      (is (bucket/failed? b))
      (is (= "negative" (:message (first (:errors b)))))
      (is (= 1 (count (filter (fn [x] (str/starts-with? (second x) "threw")) (lines b)))))))
  (testing "outside fill the exception is thrown as usual"
    (is (thrown? clojure.lang.ExceptionInfo (risky -1)))))

(deftest output-and-threads
  (bucket/trace! #'chatty #'total #'parallel)
  (testing "printed output is captured at the caller's depth"
    (let [b (bucket/fill (fn [] (chatty 1) (println "done")))]
      (is (some #{[1 "working on 1"]} (lines b)))
      (is (some #{[0 "done"]} (lines b)))))
  (testing "calls made through pmap and future are recorded"
    (let [b (bucket/fill (fn [] (parallel [[1 2] [3]]) @(future (total [4]))))]
      (is (= 3 (count (filter #{"--> bucket.wrap.trace-test/total"} (map second (lines b))))))))
  (testing "a raw thread isn't traced, but still works"
    (let [p (promise)
          b (bucket/fill (fn [] (doto (Thread. (fn [] (deliver p (total [5])))) .start .join) @p))]
      (is (= 5 (:value b)))
      (is (empty? (filter #{"--> bucket.wrap.trace-test/total"} (map second (lines b))))))))

(deftest options
  (bucket/trace! #'total #'login)
  (testing "the name and meta of the bucket"
    (let [b (bucket/fill {:name "job" :meta {:run 1}} (fn [] (total (vec (range 10)))))]
      (is (= ["job" {:run 1}] [(:name b) (:meta b)]))))
  (testing "secrets are redacted when recorded"
    (let [b (bucket/fill (fn [] (login {:user "ann" :pw "x"})))]
      (is (some #{[1 "args: [{:user \"ann\", :pw <redacted>}]"]} (lines b)))
      (is (not (re-find #"\"x\"" (pr-str (:logs b)))))))
  (testing "unknown options throw; the logging ones are the log function's now"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :capture-stdout\?"
                          (bucket/fill {:capture-stdot? false} (fn [] 1))))
    (doseq [option [:log-limits :args-limits :return-limits :secret-keys :check-secrets?
                    :log-return? :show-return :note-passed?]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option"
                            (bucket/fill {option false} (fn [] 1))))))
  (testing "passing a call's result instead of the function throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: expected a function to call, e.g. \(fill f x\)"
                          (bucket/fill (+ 1 2))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got clojure.lang.PersistentArrayMap \(a map comes first only as options\)"
                          (bucket/fill {:name "x"} {:total 6})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: expected a function to call.*got java.lang.String"
                          (bucket/fill (report [1 2 3]))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"with-tracing: expected a function"
                          (bucket/with-tracing [#'total] (+ 1 2))))))

(deftest tracing-vars
  (testing "namespaces, idempotence and undo"
    (let [added (bucket/trace! 'bucket.wrap.trace-test)]
      (is (some #{#'total} added))
      (is (not (some #{#'a-macro} added)) "macros are skipped")
      (is (= [] (bucket/trace! #'total)) "already traced")
      (is (contains? (trace/traced-vars) #'fact))
      (bucket/untrace!)
      (is (empty? (trace/traced-vars)))
      (is (= 6 (total [1 2 3])))))
  (testing "with-tracing restores only what it added"
    (bucket/trace! #'report)
    (let [b (bucket/with-tracing [#'total #'report]
              (fn [] (bucket/fill (fn [] (report [1])))))]
      (is (= 8 (count (:logs b)))))
    (is (= #{#'report} (trace/traced-vars))))
  (testing "things that can't be traced"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be traced"
                          (bucket/trace! #'a-macro)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't trace bucket"
                          (bucket/trace! 'bucket)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be traced"
                          (bucket/trace! #'clojure.core/map)))))

(deftest written-text
  (let [written-text @#'trace/written-text]
    (is (= "a" (written-text (int \a))) "a char code")
    (is (= "abc" (written-text "abc")))
    (is (= "abc" (written-text (char-array "abc"))))
    (is (= "bc" (written-text "abcd" 1 2)) "a slice of a string")
    (is (= "bc" (written-text (char-array "abcd") 1 2)) "a slice of a char array")))

(deftest first-sighting!
  (let [first-sighting! @#'trace/first-sighting!
        trace {:seen (atom #{})}
        t (Exception. "x")]
    (is (true? (first-sighting! trace t)))
    (is (false? (first-sighting! trace t)) "the same throwable is reported once")))

(deftest traced-functions-keep-their-name
  (bucket/trace! #'total)
  (is (= "bucket.wrap.trace-test/total" (format/fn-name total))
      "wrap and the <-- lines name a traced function after its var"))

(deftest fill-calls-a-function-with-its-arguments
  (bucket/trace! #'total #'report)
  (testing "f and args, like apply"
    (let [b (bucket/fill report [1 2 3])]
      (is (= "total=6" (:value b)))
      (is (= [0 "--> bucket.wrap.trace-test/report"] (first (lines b))))))
  (testing "options first, then f and args"
    (let [b (bucket/fill {:name "job"} total [1 2])]
      (is (= ["job" 3] [(:name b) (:value b)]))))
  (testing "nil options are no options"
    (is (= 3 (:value (bucket/fill nil total [1 2])))))
  (testing ":meta is the new bucket's meta"
    (is (= {:source :legacy} (:meta (bucket/fill {:meta {:source :legacy}} total [1 2])))))
  (testing "a var can be filled"
    (is (= 3 (:value (bucket/fill #'total [1 2])))))
  (testing "a thunk is the zero-argument case"
    (is (= "total=6" (:value (bucket/fill (fn [] (report [1 2 3])))))))
  (testing "(partial fill f) is a step"
    (let [step (partial bucket/fill total)]
      (is (= 3 (:value (bucket/pass (bucket/grab [1 2]) step))))
      (is (= [3 7] (:value (bucket/gather-with step [[1 2] [3 4]]))))
      (is (= 4 (:value ((bucket/brigade step (fn [n] (bucket/grab (inc n)))) [1 2]))))))
  (testing "an exception from f becomes the bucket's error"
    (is (bucket/failed? (bucket/fill risky -1)))))

(deftest fill-meta-is-a-map
  (is (= {:a 1} (:meta (trace/fill {:meta {:a 1}} (fn [] 1)))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :meta must be a map"
                        (trace/fill {:meta :merge} (fn [] 1)))))

(deftest callable?
  (is (true? (@#'trace/callable? inc)))
  (is (true? (@#'trace/callable? #'total)))
  (is (false? (@#'trace/callable? {:a 1})))
  (is (false? (@#'trace/callable? :k)))
  (is (false? (@#'trace/callable? nil))))

(deftest options-first?
  (is (true? (@#'trace/options-first? {:name "x"})))
  (is (true? (@#'trace/options-first? nil)))
  (is (false? (@#'trace/options-first? inc))))

(deftest split-fill-args
  (is (= [{} inc [1 2]] (@#'trace/split-fill-args [inc 1 2])))
  (is (= [{:name "x"} inc [1]] (@#'trace/split-fill-args [{:name "x"} inc 1])))
  (is (= [{} inc []] (@#'trace/split-fill-args [nil inc])))
  (is (= [{} inc []] (@#'trace/split-fill-args [inc]))))

(deftest interned-vars-of
  (let [interned-vars-of @#'trace/interned-vars-of
        vars (set (interned-vars-of 'bucket.wrap.trace-test))]
    (is (contains? vars #'bucket.wrap.trace-test/total))
    (is (= vars (set (interned-vars-of (the-ns 'bucket.wrap.trace-test))))
        "a symbol and a namespace object name the same namespace")))

(deftest restorable-vars
  (let [restorable-vars @#'trace/restorable-vars]
    (is (= [#'bucket.wrap.trace-test/total] (restorable-vars #'bucket.wrap.trace-test/total)))
    (is (contains? (set (restorable-vars 'bucket.wrap.trace-test)) #'bucket.wrap.trace-test/report))))

(deftest calls-are-marked
  (bucket/trace! #'risky #'safe)
  (testing "the --> and <-- entries of traced calls carry a :call marker; a throw says what"
    (let [b (bucket/fill (fn [] (safe -1)))]
      (is (= [{:event :enter :fn "bucket.wrap.trace-test/safe"}
              {:event :enter :fn "bucket.wrap.trace-test/risky"}
              {:event :exit :fn "bucket.wrap.trace-test/risky" :error "ExceptionInfo: negative"}
              {:event :exit :fn "bucket.wrap.trace-test/safe"}]
             (keep :call (:logs b)))))))

(deftest throw-text
  (is (= "ExceptionInfo: negative" (@#'trace/throw-text (ex-info "negative" {}))))
  (is (= "IllegalStateException" (@#'trace/throw-text (IllegalStateException.)))))

(deftest record!
  (let [trace {:logs (atom [])}]
    (@#'trace/record! trace {:depth 4 :value "x" :kind :output :fn "f"})
    (is (= [[4 :info "x" :output "f"]]
           (map (juxt :depth :level :value :kind :fn) @(:logs trace))))))

(deftest record-throw!
  (let [trace {:logs (atom []) :seen (atom #{})}
        place {:call-depth 4 :body-depth 5 :caller "g"}
        boom (ex-info "no" {})]
    (@#'trace/record-throw! trace place "f" boom)
    (@#'trace/record-throw! trace (dissoc place :caller) "h" boom)
    (is (= [[5 :error "threw ExceptionInfo: no" nil nil nil]
            [4 :info nil "g" true {:event :exit :fn "f" :error "ExceptionInfo: no"}]
            [4 :info nil nil true {:event :exit :fn "h" :error "ExceptionInfo: no"}]]
           (map (juxt :depth :level :value :caller :threw? :call) @(:logs trace)))
        "what was thrown is said once, where it was thrown; every call it leaves says so")))

(deftest record-value!
  (let [trace {:logs (atom []) :record-fn (bucket.record/standard :limits {:realize :all})}]
    (@#'trace/record-value! trace (recorder/raw-entry :args 1 "f" [1 {:pw "p"}]))
    (@#'trace/record-value! trace (recorder/raw-entry :args 1 "f" [(map (fn [_] (throw (ex-info "lazy" {}))) [1])]))
    (is (= [[:args "f" [1 {:pw '<redacted>}] nil]
            [:args "f" nil "ExceptionInfo"]]
           (map (juxt :kind :fn :value :unloggable) @(:logs trace)))
        "a value that throws while it is recorded is unloggable, and the call goes on")))

(deftest return-entry
  (let [handed [1]
        place {:body-depth 1 :returned-inside (atom handed)}
        trace {:logs (atom [])}
        entries [(@#'trace/return-entry trace place "f" nil handed)
                 (@#'trace/return-entry trace place "f" count [1])
                 (@#'trace/return-entry trace place "f" (fn [_] (throw (ex-info "no" {}))) 1)]]
    (doseq [e entries] (@#'trace/record! trace e))
    (is (= ["returning: (passing previous result)" "returning: 1" "returning: <could not be logged: ExceptionInfo>"]
           (map :value (printed-logs @(:logs trace)))))))

(deftest fill-notes-a-value-handed-up
  (trace/trace! #'pair #'hand-pair #'pair-size #'safe #'risky #'after-a-throw)
  (testing "a call that only hands up its last call's value says so"
    (is (= [[0 "--> bucket.wrap.trace-test/pair-size"]
            [1 "args: [1]"]
            [1 "--> bucket.wrap.trace-test/hand-pair"]
            [2 "args: [1]"]
            [2 "--> bucket.wrap.trace-test/pair"]
            [3 "args: [1]"]
            [3 "returning: [1 1]"]
            [2 "<-- bucket.wrap.trace-test/pair (bucket.wrap.trace-test/hand-pair)"]
            [2 "returning: (passing previous result)"]
            [1 "<-- bucket.wrap.trace-test/hand-pair (bucket.wrap.trace-test/pair-size)"]
            [1 "returning: 2"]
            [0 "<-- bucket.wrap.trace-test/pair-size"]]
           (lines (trace/fill pair-size 1)))))
  (testing "the log function can show it again"
    (is (= 2 (->> (trace/fill hand-pair 1)
                  :logs
                  ((log/standard :note-passed? false))
                  (filter (fn [entry] (= "returning: [1 1]" (:value entry))))
                  count))))
  (testing "after a nested call threw, the value is shown"
    (is (some #{[1 "returning: [1 1]"]} (lines (trace/fill after-a-throw 1))))))

(deftest fill-shows-a-functions-view
  (trace/trace! #'pair #'viewed-pair)
  (testing "the var's :bucket/show-return"
    (is (some #{[1 "returning: 2"]} (lines (trace/fill viewed-pair 1)))))
  (testing "others show their value"
    (is (some #{[1 "returning: [1 1]"]} (lines (trace/fill pair 1))))))

(defn thrown-view-pair {:bucket/show-return (fn [_] (throw (ex-info "no" {})))} [x] [x x])

(deftest fill-with-a-view-that-throws
  (trace/trace! #'thrown-view-pair)
  (testing "the line says so, the value stays"
    (let [filled (trace/fill thrown-view-pair 1)]
      (is (= [1 1] (:value filled)))
      (is (some #{[1 "returning: <could not be logged: ExceptionInfo>"]} (lines filled))))))

(deftest fill-traces-bucket-steps-as-wrap-does
  (bucket/trace! #'checked #'refused #'noted)
  (testing "a step's own lines inside its call, then returning: its value"
    (let [chain (fn [] (-> (bucket/grab 1) (bucket/pass checked) (bucket/pass refused)))
          filled (bucket/fill chain)]
      (is (= [[0 "--> bucket.wrap.trace-test/checked"]
              [1 "args: [1]"]
              [1 "checked 1"]
              [1 "returning: 1"]
              [0 "<-- bucket.wrap.trace-test/checked"]
              [0 "--> bucket.wrap.trace-test/refused"]
              [1 "args: [1]"]
              [0 "<-- bucket.wrap.trace-test/refused"]]
             (lines filled)))
      (is (= (lines filled)
             (lines (-> (bucket/grab 1) (bucket/pass (wrap/wrap checked)) (bucket/pass (wrap/wrap refused)))))
          "the same lines as wrap")
      (is (= {:event :exit :fn "bucket.wrap.trace-test/refused" :error "refused 1"}
             (:call (last (:logs filled))))
          "the <-- line names the new errors")))
  (testing "fill pours in the bucket f returns: its value and errors, not a bucket in a bucket"
    (let [filled (bucket/fill (fn [] (bucket/pass (bucket/grab 1) refused)))]
      (is (nil? (:value filled)))
      (is (= ["refused 1"] (map :message (:errors filled)))))
    (let [filled (bucket/fill {:name "job"} (fn [] (bucket/grab 2 :meta {:m 1})))]
      (is (= [2 "job" {:m 1}] ((juxt :value :name :meta) filled)))))
  (testing "lines already in the bucket given stay first"
    (is (= [[0 "first"]
            [0 "--> bucket.wrap.trace-test/noted"]
            [1 "noted"]
            [0 "<-- bucket.wrap.trace-test/noted"]]
           (->> (bucket/fill (fn [] (-> (bucket/grab 1) (log/info "first") noted)))
                lines
                (remove (fn [[_ text]] (or (str/starts-with? text "args:") (str/starts-with? text "returning:"))))))))
  (testing "outside fill, a traced step returns what it returned"
    (is (= [[0 "checked 1"]] (lines (checked 1))))))

(deftest fill-throw-if
  (let [boom (fn [kind] (throw (ex-info "boom" {:kind kind})))]
    (is (bucket/failed? (bucket/fill boom :minor)) ":catch by default")
    (is (thrown? clojure.lang.ExceptionInfo (bucket/fill {:throw-if any?} boom :minor)))
    (let [fatal? (fn [e] (= :fatal (:kind (ex-data e))))]
      (is (thrown? clojure.lang.ExceptionInfo (bucket/fill {:throw-if fatal?} boom :fatal)))
      (is (bucket/failed? (bucket/fill {:throw-if fatal?} boom :minor))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :throw-if must be a function"
                          (bucket/fill {:throw-if :fatal?} boom :minor)))))
