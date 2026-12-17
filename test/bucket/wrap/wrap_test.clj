(ns bucket.wrap.wrap-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.core.monad :as bucket-monad]
            [bucket.core.type :as type]
            [bucket.wrap :as wrap]
            [bucket.record :as record]
            [clojure.string :as str]
            [monad]
            [monad.instrument :as instrument]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [outputs printed printed-logs]])
  (:import [java.time Instant]))

(defn add [x y] (+ x y))

(defn add-one [x] (+ x 1))

(defn boom [& _] (throw (ex-info "explode" {:code 500})))

(defn values+depths
  "The depth and printed message of each of the bucket's log entries."
  [resp]
  (mapv (juxt :depth :value) (printed-logs resp)))

;;; Helper functions for stdout capture

(defn wrap-helper-level-3 [x]
  (println "Level 3: Processing" x)
  (* x 3))

(defn wrap-helper-level-2 [x]
  (println "Level 2: Starting with" x)
  (let [value (wrap-helper-level-3 x)]
    (println "Level 2: Got value" value)
    (+ value 10)))

(defn plain-nested [x]
  (println "Level 1: Begin nested processing")
  (let [intermediate (wrap-helper-level-2 x)]
    (println "Level 1: Intermediate value is" intermediate)
    (let [final (* intermediate 2)]
      (println "Level 1: Final value is" final)
      final)))

;;; Calling forms

(deftest wrap-calls-with-multiple-buckets
  (testing "(wrap f b1 b2) applies f to the unwrapped values"
    (let [resp (wrap/wrap add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= [] (:errors resp)))
      (is (= [[0 "--> bucket.wrap.wrap-test/add"]
              [1 "args: [1 2]"]
              [1 "returning: 3"]
              [0 "<-- bucket.wrap.wrap-test/add"]]
             (values+depths resp)))
      (is (= 0 (entry/next-depth (:logs resp))) "after the call, back at its depth"))))

(deftest wrap-returns-fn-without-buckets
  (testing "(wrap f) and (wrap opts f) return a reusable variadic fn"
    (let [plus (wrap/wrap add)
          named (wrap/wrap {:fn-name "plus"} add)]
      (is (fn? plus))
      (is (= 7 (:value (plus (bucket/grab 3) (bucket/grab 4)))))
      (is (= "plus" (:fn (first (:logs (named (bucket/grab 3) (bucket/grab 4))))))))))

(deftest wrap-with-opts-and-buckets
  (testing "(wrap opts f b1 b2) calls immediately with options"
    (let [resp (wrap/wrap {:fn-name "plus"} add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= ["--> plus" "args: [1 2]" "returning: 3" "<-- plus"]
             (printed resp))))))

(deftest wrap-single-and-zero-args
  (testing "unary and nullary functions"
    (is (= 6 (:value (wrap/wrap inc (bucket/grab 5)))))
    (let [resp ((wrap/wrap (constantly :hi)))]
      (is (= :hi (:value resp)))
      (is (= "args: []" (second (printed resp)))))))

(deftest wrap-rejects-plain-values
  (testing "with :grab-args :never, non-bucket arguments raise a helpful error"
    (let [e (try (wrap/wrap {:grab-args :never} add (bucket/grab 1) 2) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (= 1 (:index (ex-data e))))
      (is (str/includes? (ex-message e) "bucket/grab")))))

(deftest wrap-uses-fn-name-metadata
  (testing ":name metadata overrides the class-derived name"
    (let [resp (wrap/wrap (with-meta add {:name 'plus}) (bucket/grab 1) (bucket/grab 2))]
      (is (= "plus" (:fn (first (:logs resp))))))))

(defn- traced-name [f & args]
  (:fn (first (:logs (apply wrap/wrap f args)))))

(deftest wrap-names-functions
  (testing "clojure.core's functions, named from their compiled class"
    (is (= "clojure.core//" (traced-name / 1 2)))
    (is (= "clojure.core/inc" (traced-name inc 1)))
    (is (= "clojure.core/<=" (traced-name <= 1 2)))
    (is (= "clojure.core/comp/fn" (traced-name (comp inc inc) 1)))
    (is (= "clojure.core/partial/fn" (traced-name (partial + 1) 1))))
  (testing "a function defined here (method values and local fns: see wrap-jvm-test)"
    (is (= "bucket.wrap.wrap-test/add-one" (traced-name add-one 1))))
  (testing ":fn-name overrides it, in trace lines and skip warnings"
    (is (= "abs" (traced-name {:fn-name "abs"} Math/abs -1)))
    (let [failed (bucket/fail (bucket/grab 1) "boom")]
      (is (= "skipped wrap abs: the bucket has 1 error"
             (:value (last (:logs (wrap/wrap {:fn-name "abs"} Math/abs failed))))))
      (is (= "skipped bucketize abs: the bucket has 1 error"
             (:value (last (:logs ((bucket/bucketize Math/abs :fn-name "abs") failed)))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":fn-name must be a non-blank string"
                          (wrap/wrap {:fn-name :abs} Math/abs -1)))))

;;; Bucket identity, meta and logs

(deftest wrap-keeps-first-bucket-identity
  (testing "result keeps the first argument's :id/:name and merges :meta"
    (let [b1 (bucket/grab 1 :name "first" :meta {:a 1 :shared :b1})
          b2 (bucket/grab 2 :meta {:b 2 :shared :b2})
          resp (wrap/wrap add b1 b2)]
      (is (= (:id b1) (:id resp)))
      (is (= "first" (:name resp)))
      (is (= {:a 1 :b 2 :shared :b2} (:meta resp))))))

(deftest wrap-accumulates-input-logs
  (testing "input logs come first, and nested depth continues from them"
    (let [l0 {:depth 2 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "before"}
          resp (wrap/wrap add (bucket/grab 1 :logs [l0]) (bucket/grab 2))]
      (is (= l0 (first (:logs resp))))
      (is (= [[2 "--> bucket.wrap.wrap-test/add"]
              [3 "args: [1 2]"]
              [3 "returning: 3"]
              [2 "<-- bucket.wrap.wrap-test/add"]]
             (rest (values+depths resp))))
      (is (= 2 (entry/next-depth (:logs resp))) "after the call, back at its depth"))))

(deftest wrap-dedupes-shared-log-prefix
  (testing "buckets derived from one another don't duplicate shared logs"
    (let [b1 (wrap/wrap add (bucket/grab 1) (bucket/grab 1))
          b2 (bucket/pass b1 (fn [x] (wrap/wrap add (bucket/grab x) (bucket/grab 10))))
          resp (wrap/wrap add b1 b2)]
      (is (= 14 (:value resp)))
      (is (= ["args: [1 1]" "args: [2 10]" "args: [2 12]"]
             (filter (fn [x] (str/starts-with? x "args")) (printed resp))))
      (is (= [0 1 1 0 0 1 1 0 0 1 1 0] (map :depth (:logs resp)))
          "sequential calls stay at the same level"))))

(deftest wrap-merges-returned-bucket
  (testing "f may return a Bucket; its value, logs and meta are merged"
    (let [f (fn [x y] (bucket/grab (* x y) :meta {:op :mul} :logs (log/log [] "multiplying")))
          resp (wrap/wrap f (bucket/grab 3 :meta {:src :in}) (bucket/grab 4))]
      (is (= 12 (:value resp)))
      (is (= {:src :in :op :mul} (:meta resp)))
      (is (= [1 "multiplying"] (nth (values+depths resp) 2))
          "logs written inside f start at the trace depth"))))

;;; Errors

(deftest wrap-collects-all-argument-errors
  (testing "every failed argument's errors are returned, tagged with their bucket"
    (let [b1 (bucket/grab 1 :errors [{:message "first failed"}])
          b2 (bucket/grab 2 :errors [{:message "second failed"}])
          resp (wrap/wrap add b1 b2)]
      (is (= ["first failed" "second failed"] (map :message (:errors resp))))
      (is (= [nil (:id b2)] (map :bucket (:errors resp)))
          "the first argument's errors belong to the result; others record their origin")
      (is (= (:id b1) (:id resp))))))

(deftest wrap-rejects-unknown-options
  (testing "a misspelled option throws with a suggestion"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :throw-if\?"
                          (wrap/wrap {:throw-iff any?} add (bucket/grab 1) (bucket/grab 2)))))
  (testing ":catch-error? is now :throw-if"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :catch-error\?"
                          (wrap/wrap {:catch-error? false} add 1 2))))
  (testing "the logging options are gone: printing decides what is shown"
    (doseq [option [:log-args? :log-return? :log-function? :log-limits :args-limits :return-limits
                    :check-secrets? :secret-keys :show-return :note-passed? :log-skip?]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option"
                            (wrap/wrap {option false} add 1 2))))))

(deftest wrap-meta-strategy
  (testing ":meta controls how argument and returned meta combine"
    (let [b1 (bucket/grab 1 :meta {:a 1})
          b2 (bucket/grab 2 :meta {:b 2})
          f (fn [x y] (bucket/grab (+ x y) :meta {:c 3}))]
      (is (= {:a 1 :b 2 :c 3} (:meta (wrap/wrap f b1 b2))))
      (is (= {:a 1} (:meta (wrap/wrap {:meta :take-first} f b1 b2)))))))

(defn- add-three [x y z] (+ x y z))

(deftest wrap-short-circuits-on-input-error
  (testing "f is not called when an argument already carries an error"
    (let [ex (Exception. "earlier")
          resp (wrap/wrap add-three
                          (bucket/grab 1)
                          (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "earlier"}])
                          (bucket/grab 3))]
      (is (= [{:kind :reported :exception ex :message "earlier"} {:kind :reported :message "earlier"}]
             (map (fn [x] (dissoc x :bucket)) (:errors resp))))
      (is (nil? (:value resp)) "no value: f never returned one")
      (is (= [[:warning "skipped wrap bucket.wrap.wrap-test/add-three: the bucket has 2 errors"]]
             (map (juxt :level :value) (:logs resp)))
          "no trace logs (no --> line): the call never ran, only the skip")
      (is (= [[:skip "bucket.wrap.wrap-test/add-three"]] (map (juxt :kind :fn) (:logs resp)))))))

(deftest wrap-catches-exceptions
  (testing "exceptions become :error, keeping identity, meta and trace logs"
    (let [b1 (bucket/grab 1 :name "job" :meta {:user "bob"})
          resp (wrap/wrap boom b1 (bucket/grab 2))]
      (is (nil? (:value resp)))
      (is (= "explode" (:message (first (:errors resp)))))
      (is (= (:id b1) (:id resp)))
      (is (= "job" (:name resp)))
      (is (= {:user "bob"} (:meta resp)))
      (is (= ["--> bucket.wrap.wrap-test/boom" "args: [1 2]" "<-- bucket.wrap.wrap-test/boom"]
             (printed resp))))))

(deftest wrap-propagates-returned-error
  (testing "an error bucket returned by f becomes the result's error"
    (let [ex (Exception. "nope")
          resp (wrap/wrap (fn [_] (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "nope"}])) (bucket/grab 1))]
      (is (= [{:kind :reported :exception ex :message "nope"} {:kind :reported :message "nope"}] (:errors resp))))))

(deftest wrap-redacts-secret-args
  (testing "what looks like a secret is redacted when recorded, the rest kept"
    (let [resp (wrap/wrap (fn [& _] :ok) "user" "password=hunter2" {:api-key "k" :host "db"} :token "t")]
      (is (= [["user" "password=<redacted>" {:api-key '<redacted> :host "db"} :token '<redacted>]]
             (keep (fn [entry] (when (= :args (:kind entry)) (:value entry))) (:logs resp))))
      (is (not (re-find #"hunter2|\"k\"|\"t\"" (pr-str (:logs resp))))
          "the bucket's own logs never hold them"))))

;;; Nesting

(defn inner [x]
  (println "inner printing" x)
  (bucket/grab (* 3 x) :logs (log/log [] "inner log")))

(defn middle [x]
  (bucket/pass (wrap/wrap inner (bucket/grab (inc x)))
               (fn [v] (bucket/grab {:middle v}))))

(defn outer [x]
  (bucket/pass (wrap/wrap middle (bucket/grab (* 2 x)))
               (fn [v] (bucket/grab {:outer v}))))

(deftest wrap-nested-calls-depth
  (testing "wrapped calls made inside a wrapped fn nest beneath it"
    (let [resp (-> (wrap/wrap outer (bucket/grab 5))
                   (update :logs log/log "after"))]
      (is (= {:outer {:middle 33}} (:value resp)))
      (is (= [[0 "--> bucket.wrap.wrap-test/outer"]
              [1 "args: [5]"]
              [1 "--> bucket.wrap.wrap-test/middle"]
              [2 "args: [10]"]
              [2 "--> bucket.wrap.wrap-test/inner"]
              [3 "args: [11]"]
              [3 "inner printing 11"]
              [3 "inner log"]
              [3 "returning: 33"]
              [2 "<-- bucket.wrap.wrap-test/inner (bucket.wrap.wrap-test/middle)"]
              [2 "returning: {:middle 33}"]
              [1 "<-- bucket.wrap.wrap-test/middle (bucket.wrap.wrap-test/outer)"]
              [1 "returning: {:outer {:middle 33}}"]
              [0 "<-- bucket.wrap.wrap-test/outer"]
              [0 "after"]]
             (values+depths resp))))))

(deftest wrap-nested-error-short-circuits-outer
  (testing "an inner failure surfaces as the outer result's error"
    (let [f (fn [x] (bucket/pass (wrap/wrap boom (bucket/grab x))
                                 (fn [_] (bucket/grab :unreachable))))
          resp (wrap/wrap f (bucket/grab 1))]
      (is (nil? (:value resp)))
      (is (= ["explode"] (map :message (:errors resp)))))))

;;; Stdout capture

(deftest wrap-captures-stdout
  (testing "printed output is captured into logs at the trace depth"
    (let [resp (wrap/wrap plain-nested (bucket/grab 5))]
      (is (= 50 (:value resp)))
      (is (= [[0 "--> bucket.wrap.wrap-test/plain-nested"]
              [1 "args: [5]"]
              [1 "Level 1: Begin nested processing"]
              [1 "Level 2: Starting with 5"]
              [1 "Level 3: Processing 5"]
              [1 "Level 2: Got value 15"]
              [1 "Level 1: Intermediate value is 25"]
              [1 "Level 1: Final value is 50"]
              [1 "returning: 50"]
              [0 "<-- bucket.wrap.wrap-test/plain-nested"]]
             (values+depths resp))))))

(deftest wrap-log-return
  (testing "the value is recorded between args and <--, at the args depth"
    (let [resp (wrap/wrap + (bucket/grab 1) (bucket/grab 2))
          logs (:logs resp)]
      (is (= ["--> clojure.core/+" "args: [1 2]" "returning: 3" "<-- clojure.core/+"]
             (printed resp)))
      (is (= (:depth (nth logs 1)) (:depth (nth logs 2))))))
  (testing "large values are pretty-printed with continuation lines aligned"
    (let [v (into (sorted-map) (map (fn [i] [(keyword (str "item-" i)) (apply str (repeat 10 i))]) (range 8)))
          line (nth (printed (wrap/wrap identity (bucket/grab v))) 2)]
      (is (re-find #"^returning: \{:item-0 \"0000000000\",\n            :item-1" line))))
  (testing "secrets are redacted, the rest of the value kept"
    (let [line (fn [v] (nth (printed (wrap/wrap identity (bucket/grab v))) 2))]
      (is (= "returning: {:user \"ann\", :pw <redacted>}" (line {:user "ann" :pw "x"})))
      (binding [secret/*secret-keys* #{:conn}]
        (is (= "returning: {:conn <redacted>}" (line {:conn "postgres://u@h/db"}))))
      (is (= "returning: <redacted>" (line (secret/mark "t0k"))))))
  (testing "nothing is recorded when the call failed"
    (let [resp ((wrap/wrap (fn [] (throw (ex-info "boom" {})))))]
      (is (not-any? (fn [entry] (= :return (:kind entry))) (:logs resp))))))

(deftest wrap-grab-args
  (testing ":auto (default) grabs plain values; buckets pass through"
    (let [b4 (bucket/grab 4 :meta {:from :b4} :logs (log/log [] "four"))
          resp (wrap/wrap / 10 b4)]
      (is (= 5/2 (:value resp)))
      (is (= {:from :b4} (:meta resp)))
      (is (= ["four" "args: [10 4]" "returning: 5/2"]
             (remove (fn [x] (re-find #"^(-->|<--)" x)) (printed resp))))))
  (testing "a reusable function that takes plain values"
    (let [safe-div (wrap/wrap /)]
      (is (= 5/2 (:value (safe-div 10 4))))
      (is (= "Divide by zero" (:message (first (:errors (safe-div 1 0))))))))
  (testing "a map argument is an argument, never options"
    (is (= 1 (:value (wrap/wrap count {:a 1}))))
    (is (= 1 (:value (wrap/wrap {} {:a 1} :a))) "a map as the function needs options in front"))
  (testing "buckets keep their identity"
    (let [b (bucket/grab 1 :name "n")]
      (is (= [(:id b) "n" 2] ((juxt :id :name :value) (wrap/wrap inc b))))))
  (testing "a failed bucket argument still short-circuits"
    (is (bucket/failed? (wrap/wrap inc (bucket/grab nil :errors ["x"])))))
  (testing ":never requires buckets"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: argument 1 is not a bucket"
                          (wrap/wrap {:grab-args :never} inc 1)))
    (is (= 2 (:value (wrap/wrap {:grab-args :never} inc (bucket/grab 1))))))
  (testing ":always grabs buckets too, so f sees the bucket itself"
    (let [b (bucket/grab 1 :name "n")
          resp (wrap/wrap {:grab-args :always} (juxt :name :value) b)]
      (is (= ["n" 1] (:value resp)))
      (is (not= (:id b) (:id resp)))))
  (testing "invalid modes and missing functions throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"invalid :grab-args :sometimes"
                          (wrap/wrap {:grab-args :sometimes} inc 1)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: expected a function after the options map"
                          (wrap/wrap {:fn-name "f"} 1 2)))))

(deftest split-options
  (let [split-options @#'wrap/split-options]
    (is (= [{:a 1} inc 2] (split-options [{:a 1} inc 2])))
    (is (= [{} inc 2] (split-options [inc 2])) "no options map: {} is added")
    (let [b (bucket/grab 1)]
      (is (= [{} inc b] (split-options [inc b])))
      (is (= {} (first (split-options [b]))) "a leading bucket is not an options map"))))

;;; Recording options (ported from the tests of the old wrapper pipeline)

(deftest wrap-catch-error-off
  (testing ":throw-if any? lets exceptions propagate"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"explode"
                          (wrap/wrap {:throw-if any?} boom 1)))))

(deftest wrap-secret-keys
  (let [cfg {:host "db.local" :conn-str "postgres://u@h/db" :opts {:conn-str "again" :retries 3}}
        args-line (fn [resp] (second (printed resp)))]
    (testing "flagged keys are redacted at any depth, the rest of the line kept"
      (binding [secret/*secret-keys* #{:conn-str}]
        (is (= (str "args: [{:host \"db.local\",\n"
                    "        :conn-str <redacted>,\n"
                    "        :opts {:conn-str <redacted>, :retries 3}}\n"
                    "       7]")
               (args-line (wrap/wrap (fn [_ _] :ok) cfg 7))))))
    (testing "flagged once, redacted from then on: printing later can't bring them back"
      (let [recorded (binding [secret/*secret-keys* #{:conn-str}] (wrap/wrap (fn [_] :ok) cfg))]
        (is (not (re-find #"postgres|again" (args-line recorded))))
        (is (re-find #"db\.local" (args-line recorded)))))))

(deftest wrap-records-depths
  (testing "the body is one level deeper than the --> / <-- lines"
    (is (= [[0 "--> clojure.core/inc"] [1 "args: [1]"] [1 "returning: 2"] [0 "<-- clojure.core/inc"]]
           (values+depths (wrap/wrap inc 1)))))
  (testing ":spacing is a print option now, not a wrap option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spacing"
                          (wrap/wrap {:spacing 2} inc 1)))))

(deftest wrap-printed-output
  (testing "println, pr, print and printf, one entry per line"
    (let [printing (fn []
                     (println "Line 1")
                     (pr {:status "processing"})
                     (print "\nfirst part ")
                     (print "second part")
                     ;; %s, not %.1f: %f follows the JVM's locale (98,5 in German)
                     (printf "\n%d items, %s%% done\n" 42 98.5)
                     :done)]
      (is (= ["Line 1" "{:status \"processing\"}" "first part second part" "42 items, 98.5% done"]
             (outputs ((wrap/wrap printing)))))))
  (testing "blank lines are dropped"
    (is (= ["a" "b"]
           (outputs ((wrap/wrap (fn [] (println "a") (println "") (println "  ") (println "b"))))))))
  (testing "printed output is kept as f wrote it, secrets redacted, an :output entry of the call"
    (is (= [[:output "bucket.wrap.wrap-test/fn" "password=<redacted>"]]
           (->> (:logs ((wrap/wrap {:fn-name "bucket.wrap.wrap-test/fn"} (fn [] (println "password=secret123")))))
                (filter (fn [entry] (= :output (:kind entry))))
                (map (juxt :kind :fn :value))))))
  (testing "output is in the call's body, before f's own logs"
    (let [own-log (fn [] (println "printed") (bucket/grab :ok :logs (log/log [] "own" :level :warning)))
          resp ((wrap/wrap own-log))]
      (is (= [[1 :info "printed"] [1 :warning "own"]]
             (->> (:logs resp)
                  (filter (fn [entry] (contains? #{:output nil} (:kind entry))))
                  (map (juxt :depth :level :value)))))))
  (testing "after an argument's logs, one level deeper"
    (let [resp (wrap/wrap (fn [_] (println "printed")) (bucket/grab 1 :logs [{:depth 4 :time 0 :level :info :value "pre"}]))]
      (is (= [[4 "pre"] [5 "printed"]]
             (->> (printed-logs resp)
                  (filter (fn [entry] (contains? #{:output nil} (:kind entry))))
                  (map (juxt :depth :value)))))))
  (testing ":capture-stdout? false leaves the output on the console"
    (is (= "out\n" (with-out-str ((wrap/wrap {:capture-stdout? false} (fn [] (println "out"))))))))
  (testing "output printed from future and pmap is captured, because they convey bindings"
    (let [from-other-threads (fn []
                               (doall (pmap (fn [x] (println "pmap" x)) [1]))
                               @(future (println "future")))]
      (is (= ["pmap 1" "future"]
             (outputs ((wrap/wrap from-other-threads)))))))
  (testing "*err* is not captured: it stays where it was"
    (let [err (java.io.StringWriter.)
          to-stderr (fn [] (binding [*out* *err*] (println "careful!")))
          resp (binding [*err* err] ((wrap/wrap to-stderr)))]
      (is (empty? (outputs resp)))
      (is (= "careful!\n" (str err))))))

(deftest wrap-is-traced
  (testing "wrap is monad.instrument/traced on the Bucket monad: the same lines, in bucket.wrap's layout"
    (let [traced-logs (->> ((instrument/traced bucket-monad/instance add) 1 2)
                           :logs
                           (map :value))
          wrapped-logs (->> (wrap/wrap add 1 2)
                            printed
                            (map str/trim))]
      (is (= traced-logs wrapped-logs)))))

;;; Whole namespaces

(deftest wrap-ns
  (testing "a map from each public function's name to the function, wrapped"
    (let [string-steps (wrap/wrap-ns 'clojure.string)
          resp ((:upper-case string-steps) "pear")]
      (is (= "PEAR" (:value resp)))
      (is (= ["--> clojure.string/upper-case" "args: [\"pear\"]" "returning: \"PEAR\"" "<-- clojure.string/upper-case"]
             (printed resp)))))
  (testing "options apply to every function"
    (is (thrown? NullPointerException
                 ((:upper-case (wrap/wrap-ns {:throw-if any?} 'clojure.string)) nil))))
  (testing "the namespace itself is unchanged"
    (wrap/wrap-ns 'bucket.wrap.wrap-test)
    (is (= 3 (add 1 2))))
  (testing "a step for pass"
    (is (= 2 (:value (bucket/pass (bucket/grab 1) (:add-one (wrap/wrap-ns 'bucket.wrap.wrap-test)))))))
  (testing "it calls through the var, so a later redefinition is used"
    (let [steps (wrap/wrap-ns 'bucket.wrap.wrap-test)]
      (with-redefs [add-one (fn [x] (+ x 100))]
        (is (= 101 (:value ((:add-one steps) 1)))))))
  (testing "misuse throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap-ns: expected a namespace name"
                          (wrap/wrap-ns "clojure.string")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option"
                          (wrap/wrap-ns {:log-arg? false} 'clojure.string)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no namespace not.loaded is loaded"
                          (wrap/wrap-ns 'not.loaded)))))

(deftest wrap-marks-calls
  (testing "the --> and <-- entries carry a :call marker; a failed call says why"
    (let [nested (fn [x] (wrap/wrap boom x))
          resp (wrap/wrap {:fn-name "outer"} nested 1)]
      (is (= [{:event :enter :fn "outer"}
              {:event :enter :fn "bucket.wrap.wrap-test/boom"}
              {:event :exit :fn "bucket.wrap.wrap-test/boom" :error "ExceptionInfo: explode"}
              {:event :exit :fn "outer" :error "ExceptionInfo: explode"}]
             (keep :call (:logs resp)))))))

(deftest var-fn-name
  (is (= "bucket.wrap.wrap-test/add" (@#'wrap/var-fn-name #'add))))

(deftest check-ns-target!
  (is (nil? (@#'wrap/check-ns-target! 'clojure.string)))
  (is (thrown? clojure.lang.ExceptionInfo (@#'wrap/check-ns-target! :clojure.string))))

(defn- boom-thunk [] (throw (ex-info "boom" {})))

(deftest traced-options
  (let [options (@#'wrap/traced-options inc "f" nil nil)]
    (is (= "f" (:name options)))
    (is (= {:kind :enter :fn "f" :value nil :depth 0 :call {:event :enter :fn "f"}}
           ((:entry options) [:enter "f"])))
    (is (false? (:capture-stdout? options)) "the step captures what f prints, not the trace")
    (is (= type/attempt (:attempt options)))
    (is (thrown? clojure.lang.ExceptionInfo
                 ((:attempt (@#'wrap/traced-options inc "f" nil any?)) boom-thunk)))))

(deftest trace
  (testing "a step in, a step out: the trace lines around the step's own logs"
    (let [checked (fn [x] (log/info (bucket/grab x) "checked"))
          made ((wrap/trace checked :fn-name "check") 1)]
      (is (= 1 (:value made)))
      (is (= ["--> check" "args: [1]" "checked" "returning: 1" "<-- check"] (printed made)))))
  (testing "a failed step: no returning: line, the <-- line names the error"
    (let [made ((wrap/trace (wrap/step boom) :fn-name "boom") 1)]
      (is (bucket/failed? made))
      (is (= ["--> boom" "args: [1]" "<-- boom"] (printed made)))))
  (testing "a step that throws: the exception is the error"
    (is (= [:thrown] (map :kind (:errors ((wrap/trace (fn [_] (throw (ex-info "out" {})))) 1))))))
  (testing ":throw-if any? lets it through"
    (is (thrown? clojure.lang.ExceptionInfo ((wrap/trace (fn [_] (throw (ex-info "out" {}))) :throw-if any?) 1))))
  (testing "secrets in the arguments stay marked and are hidden from what is recorded"
    (let [made ((wrap/trace (fn [pw] (log/info (bucket/grab (secret/secret? pw)) (str "got " (secret/reveal pw)))))
                (secret/mark "hunter22"))]
      (is (true? (:value made)))
      (is (not (str/includes? (pr-str (:logs made)) "hunter22")))))
  (testing "options are checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"trace: unknown option :capture-stdout\?"
                          (wrap/trace inc :capture-stdout? true)))))

(defn- counted-pair {:bucket/show-return count} [x] [x x])

(deftest wrap-return-views
  (let [returning (fn [lines] (filter (fn [message] (str/starts-with? message "returning: ")) lines))
        inner (wrap/wrap {:fn-name "inner"} (fn [x] [x x]))
        outer (wrap/wrap {:fn-name "outer"} (fn [x] (inner x)))]
    (testing "a call handing up its nested call's value says so"
      (is (= ["returning: [1 1]" "returning: (passing previous result)"] (returning (printed (outer 1))))))
    (testing "the log function can show it again"
      (is (= ["returning: [1 1]" "returning: [1 1]"]
             (->> (:logs (outer 1))
                  ((log/standard :note-passed? false))
                  (map :value)
                  returning))))
    (testing "a var's :bucket/show-return picks what the line shows, as wrap-ns passes it"
      (is (= ["returning: 2"] (returning (printed (wrap/wrap #'counted-pair 1))))))
    (testing "and so does a function's"
      (is (= ["returning: 2"] (returning (printed (wrap/wrap (with-meta (fn [x] [x x]) {:bucket/show-return count}) 1))))))
    (testing "a view that throws: the line says so, the call succeeds"
      (let [result (wrap/wrap (with-meta (fn [x] (inc x)) {:bucket/show-return (fn [_] (throw (ex-info "no" {})))}) 1)]
        (is (= 2 (:value result)))
        (is (empty? (:errors result)))
        (is (= ["returning: <could not be logged: ExceptionInfo>"] (returning (printed result))))))))

(deftest step
  (testing "the value, the printed lines as logs, no trace"
    (let [made ((wrap/step (fn [x] (println "working on" x) (inc x))) 1)]
      (is (= 2 (:value made)))
      (is (= ["working on 1"] (map :value (:logs made))))
      (is (= [:output] (map :kind (:logs made))))))
  (testing "a throw becomes the error, as thrown"
    (let [made ((wrap/step (fn [] (throw (ex-info "boom" {})))))]
      (is (nil? (:value made)))
      (is (= [[:thrown "boom"]] (map (juxt :kind :message) (:errors made))))))
  (testing "a bucket returned is joined"
    (let [made ((wrap/step (fn [x] (log/info (bucket/grab x) "logged"))) 1)]
      (is (= 1 (:value made)))
      (is (= ["logged"] (map :value (:logs made))))))
  (testing ":capture-stdout? false lets the output through"
    (is (= "out\n" (with-out-str ((wrap/step (fn [] (println "out")) :capture-stdout? false))))))
  (testing ":throw-if lets through what pred accepts, catches the rest"
    (let [let-through (fn [e] (= :fatal (:kind (ex-data e))))
          made (wrap/step (fn [kind] (throw (ex-info "boom" {:kind kind}))) :throw-if let-through)]
      (is (thrown? clojure.lang.ExceptionInfo (made :fatal)))
      (is (bucket/failed? (made :minor)))))
  (testing "a throw-if pred that throws catches the original failure"
    (is (bucket/failed? ((wrap/step boom-thunk :throw-if (fn [_] (throw (ex-info "pred" {}))))))))
  (testing ":throw-if must be a function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"step: :throw-if must be a function"
                          (wrap/step inc :throw-if :fatal?))))
  (testing ":throw-if any? lets the exception through"
    (is (thrown? clojure.lang.ExceptionInfo ((wrap/step (fn [] (throw (ex-info "boom" {}))) :throw-if any?)))))
  (testing ":record-fn keeps what it keeps of the printed lines"
    (is (empty? (:logs ((wrap/step (fn [] (println "out")) :record-fn (record/standard :output? false)))))))
  (testing "printed secrets are redacted"
    (is (not (str/includes? (pr-str (:logs ((wrap/step (fn [] (println "Bearer abc.def.ghi"))))))
                            "abc.def.ghi"))))
  (testing "by default marked arguments reach f still marked"
    (is (true? (:value ((wrap/step secret/secret?) (secret/mark "hunter22"))))))
  (testing ":unmark-args :auto unwraps them, hidden from what f prints and throws"
    (let [made ((wrap/step (fn [pw] (println "using" pw) (throw (ex-info (str "bad " pw) {}))) :unmark-args :auto)
                (secret/mark "hunter22"))]
      (is (false? (secret/secret? (:value ((wrap/step identity :unmark-args :auto) (secret/mark "hunter22"))))))
      (is (not (str/includes? (pr-str (:logs made)) "hunter22")))
      (is (= "bad <redacted>" (:message (first (:errors made)))))))
  (testing "options are checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"step: unknown option :capture"
                          (wrap/step inc :capture true)))))
