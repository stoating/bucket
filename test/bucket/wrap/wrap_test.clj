(ns bucket.wrap.wrap-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.core.monad :as bucket-monad]
            [bucket.core.type :as type]
            [bucket.wrap :as wrap]
            [bucket.wrap.recorder :as recorder]
            [clojure.string :as str]
            [monad]
            [monad.instrument :as instrument]
            [clojure.test :refer [deftest is testing]])
  (:import [java.time Instant]))

(defn add [x y] (+ x y))

(defn add-one [x] (+ x 1))

(defn boom [& _] (throw (ex-info "explode" {:code 500})))

(defn values+depths [resp]
  (mapv (juxt :depth :value) (:logs resp)))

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
  (testing "(wrap f) and (wrap f opts) return a reusable variadic fn"
    (let [plus (wrap/wrap add)
          quiet (wrap/wrap {:log-function? false :log-args? false :log-return? false} add)]
      (is (fn? plus))
      (is (= 7 (:value (plus (bucket/grab 3) (bucket/grab 4)))))
      (is (= [] (:logs (quiet (bucket/grab 3) (bucket/grab 4))))))))

(deftest wrap-with-opts-and-buckets
  (testing "(wrap f opts b1 b2) calls immediately with options"
    (let [resp (wrap/wrap {:log-args? false} add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= ["--> bucket.wrap.wrap-test/add" "returning: 3" "<-- bucket.wrap.wrap-test/add"]
             (map :value (:logs resp)))))))

(deftest wrap-single-and-zero-args
  (testing "unary and nullary functions"
    (is (= 6 (:value (wrap/wrap inc (bucket/grab 5)))))
    (let [resp ((wrap/wrap (constantly :hi)))]
      (is (= :hi (:value resp)))
      (is (= "args: []" (:value (second (:logs resp))))))))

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
      (is (= "--> plus" (:value (first (:logs resp))))))))

(defn- traced-name [f & args]
  (subs (:value (first (:logs (apply wrap/wrap f args)))) 4))

(defn- make-anon [] (fn [x] x))
(defn- make-local [] (letfn [(price [x] x)] price))

(deftest wrap-names-functions
  (testing "names rebuilt from the compiled class"
    (is (= "clojure.core//" (traced-name / 1 2)))
    (is (= "clojure.core/inc" (traced-name inc 1)))
    (is (= "clojure.core/<=" (traced-name <= 1 2)))
    (is (= "Math/abs" (traced-name Math/abs -1)))
    (is (= "String/.toUpperCase" (traced-name String/.toUpperCase "a")))
    (is (= "StringBuilder/new" (traced-name StringBuilder/new "a")))
    (is (= "clojure.core/comp/fn" (traced-name (comp inc inc) 1)))
    (is (= "clojure.core/partial/fn" (traced-name (partial + 1) 1)))
    (is (= "bucket.wrap.wrap-test/make-anon/fn" (traced-name (make-anon) 1)))
    (is (= "bucket.wrap.wrap-test/price" (traced-name (make-local) 1)))
    (is (= "bucket.wrap.wrap-test/fn" (traced-name (fn [x] (inc x)) 1))))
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
             (filter (fn [x] (str/starts-with? x "args")) (map :value (:logs resp)))))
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
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :log-args\?"
                          (wrap/wrap {:log-arg? false} add (bucket/grab 1) (bucket/grab 2))))))

(deftest wrap-meta-strategy
  (testing ":meta controls how argument and returned meta combine"
    (let [b1 (bucket/grab 1 :meta {:a 1})
          b2 (bucket/grab 2 :meta {:b 2})
          f (fn [x y] (bucket/grab (+ x y) :meta {:c 3}))]
      (is (= {:a 1 :b 2 :c 3} (:meta (wrap/wrap f b1 b2))))
      (is (= {:a 1} (:meta (wrap/wrap {:meta :take-first} f b1 b2)))))))

(deftest wrap-short-circuits-on-input-error
  (testing "f is not called when an argument already carries an error"
    (let [called (atom false)
          ex (Exception. "earlier")
          resp (wrap/wrap (fn [& _] (reset! called true))
                          (bucket/grab 1)
                          (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "earlier"}])
                          (bucket/grab 3))]
      (is (false? @called))
      (is (= [{:kind :reported :exception ex :message "earlier"} {:kind :reported :message "earlier"}]
             (map (fn [x] (dissoc x :bucket)) (:errors resp))))
      (is (nil? (:value resp)))
      (is (= [[:warning "skipped wrap bucket.wrap.wrap-test/fn: the bucket has 2 errors"]]
             (map (juxt :level :value) (:logs resp)))
          "no trace logs for a call that never ran, only the skip")))
  (testing ":log-skip? false leaves no log"
    (is (= [] (:logs (wrap/wrap {:log-skip? false} inc (bucket/grab nil :errors ["x"])))))))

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
             (map :value (:logs resp)))))))

(deftest wrap-propagates-returned-error
  (testing "an error bucket returned by f becomes the result's error"
    (let [ex (Exception. "nope")
          resp (wrap/wrap (fn [_] (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "nope"}])) (bucket/grab 1))]
      (is (= [{:kind :reported :exception ex :message "nope"} {:kind :reported :message "nope"}] (:errors resp))))))

(deftest wrap-redacts-secret-args
  (testing "argument logging redacts password-like values by default"
    (let [resp (wrap/wrap (fn [_ _] :ok) (bucket/grab "user") (bucket/grab "password=hunter2"))]
      (is (= "* log redacted *" (:value (second (:logs resp))))))
    (let [resp (wrap/wrap {:check-secrets? false} (fn [_ _] :ok)
                          (bucket/grab "user") (bucket/grab "password=hunter2"))]
      (is (= "args: [\"user\" \"password=hunter2\"]" (:value (second (:logs resp))))))))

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
  (testing ":log-return? false turns it off"
    (is (not-any? (fn [x] (re-find #"^returning" (:value x)))
                  (:logs (wrap/wrap {:log-return? false} + (bucket/grab 1) (bucket/grab 2))))))
  (testing "by default the value is logged between args and <--, at the args depth"
    (let [resp (wrap/wrap + (bucket/grab 1) (bucket/grab 2))
          logs (:logs resp)]
      (is (= ["--> clojure.core/+" "args: [1 2]" "returning: 3" "<-- clojure.core/+"]
             (map :value logs)))
      (is (= (:depth (nth logs 1)) (:depth (nth logs 2))))))
  (testing "large values are pretty-printed with continuation lines aligned"
    (let [v (into (sorted-map) (map (fn [i] [(keyword (str "item-" i)) (apply str (repeat 10 i))]) (range 8)))
          line (:value (nth (:logs (wrap/wrap {:log-return? true} identity (bucket/grab v))) 2))]
      (is (re-find #"^returning: \{:item-0 \"0000000000\",\n            :item-1" line))))
  (testing "secrets are redacted"
    (let [line (fn [opts v] (:value (nth (:logs (wrap/wrap (merge {:log-return? true} opts) identity (bucket/grab v))) 2)))]
      (is (= "returning: {:user \"ann\", :pw <redacted>}"
             (line {:secret-keys #{:pw} :check-secrets? false} {:user "ann" :pw "x"})))
      (is (= "* log redacted *" (line {} {:user "ann" :pw "x"}))
          "the password heuristic hides the whole line, like it does for args")
      (is (= "returning: <redacted>" (line {} (secret/mark "t0k"))))))
  (testing "nothing is logged when the call failed"
    (let [resp ((wrap/wrap {:log-return? true} (fn [] (throw (ex-info "boom" {})))))]
      (is (not-any? (fn [x] (re-find #"^returning" (:value x))) (:logs resp))))))

(deftest wrap-grab-args
  (testing ":auto (default) grabs plain values; buckets pass through"
    (let [b4 (bucket/grab 4 :meta {:from :b4} :logs (log/log [] "four"))
          resp (wrap/wrap / 10 b4)]
      (is (= 5/2 (:value resp)))
      (is (= {:from :b4} (:meta resp)))
      (is (= ["four" "args: [10 4]" "returning: 5/2"]
             (remove (fn [x] (re-find #"^(-->|<--)" x)) (map :value (:logs resp)))))))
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
                          (wrap/wrap {:log-args? false} 1 2)))))

(deftest split-options
  (let [split-options @#'wrap/split-options]
    (is (= [{:a 1} inc 2] (split-options [{:a 1} inc 2])))
    (is (= [{} inc 2] (split-options [inc 2])) "no options map: {} is added")
    (let [b (bucket/grab 1)]
      (is (= [{} inc b] (split-options [inc b])))
      (is (= {} (first (split-options [b]))) "a leading bucket is not an options map"))))

;;; Recording options (ported from the tests of the old wrapper pipeline)

(def ^:private quiet
  "wrap's options that leave only printed output in the logs."
  {:log-function? false :log-args? false :log-return? false})

(deftest wrap-catch-error-off
  (testing ":catch-error? false lets exceptions propagate"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"explode"
                          (wrap/wrap {:catch-error? false} boom 1)))))

(deftest wrap-secret-keys
  (let [cfg {:host "db.local" :conn-str "postgres://u@h/db" :opts {:conn-str "again" :retries 3}}
        args-line (fn [resp] (:value (second (:logs resp))))]
    (testing "values under :secret-keys are redacted at any depth, the rest of the line kept"
      (is (= (str "args: [{:host \"db.local\",\n"
                  "        :conn-str <redacted>,\n"
                  "        :opts {:conn-str <redacted>, :retries 3}}\n"
                  "       7]")
             (args-line (wrap/wrap {:secret-keys #{:conn-str}} (fn [_ _] :ok) cfg 7)))))
    (testing "flagged keys apply even when :check-secrets? is off"
      (is (not (re-find #"postgres"
                        (args-line (wrap/wrap {:secret-keys #{:conn-str} :check-secrets? false} (fn [_] :ok) cfg))))))
    (testing "keys in bucket.log.secret/*secret-keys* are redacted without options"
      (binding [secret/*secret-keys* #{:conn-str}]
        (let [line (args-line (wrap/wrap (fn [_] :ok) cfg))]
          (is (not (re-find #"postgres|again" line)))
          (is (re-find #"db\.local" line)))))))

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
             (map :value (:logs ((wrap/wrap quiet printing))))))))
  (testing "blank lines are dropped"
    (is (= ["a" "b"]
           (map :value (:logs ((wrap/wrap quiet (fn [] (println "a") (println "") (println "  ") (println "b")))))))))
  (testing "printed output is not redacted as password-like: it is what f wrote"
    (is (= ["password=secret123"]
           (map :value (:logs ((wrap/wrap quiet (fn [] (println "password=secret123")))))))))
  (testing "without --> / <-- lines, output is at the caller's depth, before f's own logs"
    (let [own-log (fn [] (println "printed") (bucket/grab :ok :logs (log/log [] "own" :level :warning)))
          resp ((wrap/wrap quiet own-log))]
      (is (= [[0 :info "printed"] [0 :warning "own"]]
             (map (juxt :depth :level :value) (:logs resp))))))
  (testing "after an argument's logs, at their depth"
    (let [resp (wrap/wrap quiet (fn [_] (println "printed")) (bucket/grab 1 :logs [{:depth 4 :time 0 :level :info :value "pre"}]))]
      (is (= [[4 "pre"] [4 "printed"]] (values+depths resp)))))
  (testing ":redirect-stdout? false leaves the output on the console"
    (is (= "out\n" (with-out-str ((wrap/wrap {:redirect-stdout? false} (fn [] (println "out"))))))))
  (testing "output printed from future and pmap is captured, because they convey bindings"
    (let [from-other-threads (fn []
                               (doall (pmap (fn [x] (println "pmap" x)) [1]))
                               @(future (println "future")))]
      (is (= ["pmap 1" "future"]
             (map :value (:logs ((wrap/wrap quiet from-other-threads))))))))
  (testing "*err* is not captured: it stays where it was"
    (let [err (java.io.StringWriter.)
          to-stderr (fn [] (binding [*out* *err*] (println "careful!")))
          resp (binding [*err* err] ((wrap/wrap quiet to-stderr)))]
      (is (empty? (:logs resp)))
      (is (= "careful!\n" (str err))))))

(deftest wrap-is-traced
  (testing "wrap is monad.instrument/traced on the Bucket monad: the same lines, in bucket.wrap's layout"
    (let [traced-logs (->> ((instrument/traced bucket-monad/instance add) 1 2)
                           :logs
                           (map :value))
          wrapped-logs (->> (wrap/wrap add 1 2)
                            :logs
                            (map (fn [entry] (str/trim (:value entry)))))]
      (is (= traced-logs wrapped-logs)))))

;;; Whole namespaces

(deftest wrap-ns
  (testing "a map from each public function's name to the function, wrapped"
    (let [string-steps (wrap/wrap-ns 'clojure.string)
          resp ((:upper-case string-steps) "pear")]
      (is (= "PEAR" (:value resp)))
      (is (= ["--> clojure.string/upper-case" "args: [\"pear\"]" "returning: \"PEAR\"" "<-- clojure.string/upper-case"]
             (map :value (:logs resp))))))
  (testing "options apply to every function"
    (is (= [] (:logs ((:upper-case (wrap/wrap-ns quiet 'clojure.string)) "pear")))))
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

(deftest traced-options
  (let [call (bucket/grab [1] :logs [{:depth 2 :time 0 :level :info :value "pre"}])
        options (@#'wrap/traced-options "f" call recorder/defaults)]
    (is (= "f" (:name options)))
    (is (= {:value "--> f" :depth 2 :call {:event :enter :fn "f"}} ((:entry options) [:enter "f"])))
    (is (true? (:capture-output? options)))
    (is (= type/attempt (:attempt options)))
    (is (= @#'wrap/run-plainly (:attempt (@#'wrap/traced-options "f" call (assoc recorder/defaults :catch-error? false)))))))

(deftest run-plainly
  (is (= [1 nil] (@#'wrap/run-plainly (fn [] 1))))
  (is (thrown? clojure.lang.ExceptionInfo (@#'wrap/run-plainly boom))))

(deftest call-traced
  (testing "the call bucket continues with the traced call's value and logs"
    (let [call (bucket/grab [1 2] :name "job")
          resp (@#'wrap/call-traced add "add" call {})]
      (is (= [(:id call) "job" 3] ((juxt :id :name :value) resp)))
      (is (= ["--> add" "args: [1 2]" "returning: 3" "<-- add"] (map :value (:logs resp)))))))
