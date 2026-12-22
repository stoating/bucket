(ns bucket.wrap-test
  "Tests of bucket.wrap, running functions as bucket steps and recording
   their calls, one deftest per function: the standard calls first, then
   the edge cases. The parts are tested in wrap/."
  (:require [bucket :as bucket]
            [bucket.error.entry :as error-entry]
            [bucket.error.print :as error-print]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.monad :as bucket-monad]
            [bucket.record :as record]
            [bucket.spouts.serialize :as serialize]
            [bucket.util.format :as format]
            [bucket.wrap :as wrap]
            [bucket.wrap.trace :as trace]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [monad.instrument :as instrument]
            [schema-check :refer [misusing]]
            [test-helpers :refer [outputs printed printed-logs]])
  (:import [java.time Instant]))

(use-fixtures :each (fn [t] (try (t) (finally (wrap/untrace!)))))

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

(defn- lines
  "The depth and printed message of each of the bucket's log entries."
  [b]
  (mapv (juxt :depth :value) (printed-logs b)))

(defn thrown-view-pair {:bucket/show-return (fn [_] (throw (ex-info "no" {})))} [x] [x x])

(defn- boom-thunk [] (throw (ex-info "boom" {})))

(defn boom [& _] (throw (ex-info "explode" {:code 500})))

(defn add [x y] (+ x y))

(defn add-one [x] (+ x 1))

(defn values+depths
  "The depth and printed message of each of the bucket's log entries."
  [resp]
  (mapv (juxt :depth :value) (printed-logs resp)))

(defn- traced-name [f & args]
  (:fn (first (:logs (apply wrap/wrap f args)))))

(defn- add-three [x y z] (+ x y z))

(defn inner [x]
  (println "inner printing" x)
  (bucket/grab (* 3 x) :logs (log/log [] "inner log")))

(defn middle [x]
  (bucket/pass (wrap/wrap inner (bucket/grab (inc x)))
               (fn [v] (bucket/grab {:middle v}))))

(defn outer [x]
  (bucket/pass (wrap/wrap middle (bucket/grab (* 2 x)))
               (fn [v] (bucket/grab {:outer v}))))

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

(defn- counted-pair {:bucket/show-return count} [x] [x x])

(defn check-password [user pw] (and (= user "ann") (= pw "hunter2")))

(defn- texts [b] (printed b))

(defn- leaks? [b] (some (fn [x] (str/includes? x "hunter2")) (texts b)))

(defn- wrap-unwrapping
  "wrap with :unwrap-secrets? true: marked arguments reach f unwrapped."
  [f & args]
  (apply wrap/wrap {:unwrap-secrets? true} f args))

(deftest step
  (testing "standard: the value, the printed lines as logs, no trace"
    (let [made ((wrap/step (fn [x] (println "working on" x) (inc x))) 1)]
      (is (= 2 (:value made)))
      (is (= ["working on 1"] (map :value (:logs made))))
      (is (= [:output] (map :kind (:logs made))))))
  (testing "standard: a throw becomes the error, as thrown"
    (let [made ((wrap/step (fn [] (throw (ex-info "boom" {})))))]
      (is (nil? (:value made)))
      (is (= [[:thrown "boom"]] (map (juxt :kind :message) (:errors made))))))
  (testing "standard: a bucket returned is joined"
    (let [made ((wrap/step (fn [x] (log/info (bucket/grab x) "logged"))) 1)]
      (is (= 1 (:value made)))
      (is (= ["logged"] (map :value (:logs made))))))
  (testing "standard: :capture-stdout? false lets the output through"
    (is (= "out\n" (with-out-str ((wrap/step (fn [] (println "out")) :capture-stdout? false))))))
  (testing "standard: :throw-if lets through what pred accepts, catches the rest"
    (let [let-through (fn [e] (= :fatal (:kind (ex-data e))))
          made (wrap/step (fn [kind] (throw (ex-info "boom" {:kind kind}))) :throw-if let-through)]
      (is (thrown? clojure.lang.ExceptionInfo (made :fatal)))
      (is (bucket/failed? (made :minor)))))
  (testing "standard: :throw-if any? lets the exception through"
    (is (thrown? clojure.lang.ExceptionInfo ((wrap/step (fn [] (throw (ex-info "boom" {}))) :throw-if any?)))))
  (testing "standard: :record-fn keeps what it keeps of the printed lines"
    (is (empty? (:logs ((wrap/step (fn [] (println "out")) :record-fn (record/standard :output? false)))))))
  (testing "standard: by default marked arguments reach f still marked"
    (is (true? (:value ((wrap/step secret/secret?) (secret/mark "hunter22"))))))
  (testing "standard: :unwrap-secrets? true unwraps them, hidden from what f prints and throws"
    (let [made ((wrap/step (fn [pw] (println "using" pw) (throw (ex-info (str "bad " pw) {}))) :unwrap-secrets? true)
                (secret/mark "hunter22"))]
      (is (false? (secret/secret? (:value ((wrap/step identity :unwrap-secrets? true) (secret/mark "hunter22"))))))
      (is (not (str/includes? (pr-str (:logs made)) "hunter22")))
      (is (= "bad <redacted>" (:message (first (:errors made)))))))
  (testing "edge: a throw-if pred that throws catches the original failure"
    (is (bucket/failed? ((wrap/step boom-thunk :throw-if (fn [_] (throw (ex-info "pred" {}))))))))
  (testing "edge: :throw-if must be a function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"step: :throw-if must be a function"
                          (wrap/step inc :throw-if :fatal?))))
  (testing "edge: printed secrets are redacted"
    (is (not (str/includes? (pr-str (:logs ((wrap/step (fn [] (println "Bearer abc.def.ghi"))))))
                            "abc.def.ghi"))))
  (testing "edge: options are checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"step: unknown option :capture"
                          (misusing (fn [] (wrap/step inc :capture true)))))))

(deftest trace
  (testing "standard: a step in, a step out: the trace lines around the step's own logs"
    (let [checked (fn [x] (log/info (bucket/grab x) "checked"))
          made ((wrap/trace checked :fn-name "check") 1)]
      (is (= 1 (:value made)))
      (is (= ["--> check" "args: [1]" "checked" "returning: 1" "<-- check"] (printed made)))))
  (testing "standard: a failed step: no returning: line, the <-- line names the error"
    (let [made ((wrap/trace (wrap/step boom) :fn-name "boom") 1)]
      (is (bucket/failed? made))
      (is (= ["--> boom" "args: [1]" "<-- boom"] (printed made)))))
  (testing "standard: a step that throws: the exception is the error"
    (is (= [:thrown] (map :kind (:errors ((wrap/trace (fn [_] (throw (ex-info "out" {})))) 1))))))
  (testing "standard: :throw-if any? lets it through"
    (is (thrown? clojure.lang.ExceptionInfo ((wrap/trace (fn [_] (throw (ex-info "out" {}))) :throw-if any?) 1))))
  (testing "edge: secrets in the arguments stay marked and are hidden from what is recorded"
    (let [made ((wrap/trace (fn [pw] (log/info (bucket/grab (secret/secret? pw)) (str "got " (secret/reveal pw)))))
                (secret/mark "hunter22"))]
      (is (true? (:value made)))
      (is (not (str/includes? (pr-str (:logs made)) "hunter22")))))
  (testing "standard: inside fill, recorded as a traced var's call: its --> line streamed as it starts"
    (let [streamed (atom [])
          outer (wrap/trace (fn [xs] (log/info (bucket/grab (total xs)) "summed")) :fn-name "sum it")
          made (bucket/with-tracing [#'total]
                 (fn [] (bucket/fill {:stream-fn (fn [entry] (swap! streamed conj [(:kind entry) (:fn entry)]))} outer [1 2])))]
      (is (= 3 (:value made)))
      (is (= ["--> sum it" "args: [[1 2]]" "--> bucket.wrap-test/total" "args: [[1 2]]" "returning: 3"
              "<-- bucket.wrap-test/total (sum it)" "summed" "returning: 3" "<-- sum it"]
             (printed made)))
      (is (= [[:enter "sum it"] [:args "sum it"] [:enter "bucket.wrap-test/total"]] (take 3 @streamed))
          "its --> streamed before the calls inside it")))
  (testing "standard: inside fill, a failed step keeps its value; one that throws fails, :throw-if as outside"
    (let [kept (bucket/fill (wrap/trace (fn [_] (assoc (bucket/fail (bucket/grab nil) "no") :value {:kept 1}))) nil)]
      (is (= {:kept 1} (:value kept)))
      (is (bucket/failed? kept)))
    (is (= [:thrown] (map :kind (:errors (bucket/fill (wrap/trace (fn [_] (throw (ex-info "out" {})))) nil)))))
    (is (bucket/failed? (bucket/fill (wrap/trace (fn [_] (throw (ex-info "out" {}))) :throw-if any?) nil))
        "fill catches what trace lets through"))
  (testing "edge: options are checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"trace: unknown option :capture-stdout\?"
                          (misusing (fn [] (wrap/trace inc :capture-stdout? true)))))))

(deftest wrapped-fn
  (let [wrapped-fn @#'wrap/wrapped-fn]
    (testing "standard: (bucketize (trace (step f))): plain values in, a bucket with the trace out"
      (let [b ((wrapped-fn add {}) 1 2)]
        (is (= 3 (:value b)))
        (is (= "--> bucket.wrap-test/add" (first (printed b))))))
    (testing "standard: :fn-name names the trace lines"
      (is (= "--> adding" (first (printed ((wrapped-fn add {:fn-name "adding"}) 1 2))))))
    (testing "edge: its options are checked when made"
      (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (wrapped-fn add {:log-args? false}))))))))

(deftest wrap
  (testing "standard: (wrap f b1 b2) applies f to the unwrapped values"
    (let [resp (wrap/wrap add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= [] (:errors resp)))
      (is (= [[0 "--> bucket.wrap-test/add"]
              [1 "args: [1 2]"]
              [1 "returning: 3"]
              [0 "<-- bucket.wrap-test/add"]]
             (values+depths resp)))
      (is (= 0 (entry/next-depth (:logs resp))) "after the call, back at its depth")))
  (testing "standard: (wrap f) and (wrap opts f) return a reusable variadic fn"
    (let [plus (wrap/wrap add)
          named (wrap/wrap {:fn-name "plus"} add)]
      (is (fn? plus))
      (is (= 7 (:value (plus (bucket/grab 3) (bucket/grab 4)))))
      (is (= "plus" (:fn (first (:logs (named (bucket/grab 3) (bucket/grab 4)))))))))
  (testing "standard: (wrap opts f b1 b2) calls immediately with options"
    (let [resp (wrap/wrap {:fn-name "plus"} add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= ["--> plus" "args: [1 2]" "returning: 3" "<-- plus"]
             (printed resp)))))
  (testing "standard: unary and nullary functions"
    (is (= 6 (:value (wrap/wrap inc (bucket/grab 5)))))
    (let [resp ((wrap/wrap (constantly :hi)))]
      (is (= :hi (:value resp)))
      (is (= "args: []" (second (printed resp))))))
  (testing "standard: :name metadata overrides the class-derived name"
    (let [resp (wrap/wrap (with-meta add {:name 'plus}) (bucket/grab 1) (bucket/grab 2))]
      (is (= "plus" (:fn (first (:logs resp)))))))
  (testing "standard: clojure.core's functions, named from their compiled class"
    (is (= "clojure.core//" (traced-name / 1 2)))
    (is (= "clojure.core/inc" (traced-name inc 1)))
    (is (= "clojure.core/<=" (traced-name <= 1 2)))
    (is (= "clojure.core/comp/fn" (traced-name (comp inc inc) 1)))
    (is (= "clojure.core/partial/fn" (traced-name (partial + 1) 1))))
  (testing "standard: a function defined here (method values and local fns: see wrap-jvm-test)"
    (is (= "bucket.wrap-test/add-one" (traced-name add-one 1))))
  (testing "standard: :fn-name overrides it, in trace lines and skip warnings"
    (is (= "abs" (traced-name {:fn-name "abs"} Math/abs -1)))
    (let [failed (bucket/fail (bucket/grab 1) "boom")]
      (is (= "skipped wrap abs: the bucket has 1 error"
             (:value (last (:logs (wrap/wrap {:fn-name "abs"} Math/abs failed))))))
      (is (= "skipped bucketize abs: the bucket has 1 error"
             (:value (last (:logs ((bucket/bucketize Math/abs :fn-name "abs") failed)))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":fn-name must be a non-blank string"
                          (misusing (fn [] (wrap/wrap {:fn-name :abs} Math/abs -1))))))
  (testing "standard: the default grabs plain values; buckets pass through"
    (let [b4 (bucket/grab 4 :meta {:from :b4} :logs (log/log [] "four"))
          resp (wrap/wrap / 10 b4)]
      (is (= 5/2 (:value resp)))
      (is (= {:from :b4} (:meta resp)))
      (is (= ["four" "args: [10 4]" "returning: 5/2"]
             (remove (fn [x] (re-find #"^(-->|<--)" x)) (printed resp))))))
  (testing "standard: a reusable function that takes plain values"
    (let [safe-div (wrap/wrap /)]
      (is (= 5/2 (:value (safe-div 10 4))))
      (is (= "Divide by zero" (:message (first (:errors (safe-div 1 0))))))))
  (testing "standard: buckets keep their identity"
    (let [b (bucket/grab 1 :name "n")]
      (is (= [(:id b) "n" 2] ((juxt :id :name :value) (wrap/wrap inc b))))))
  (testing "standard: (constantly false) requires buckets"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: argument 1 is not a bucket"
                          (wrap/wrap {:grab-if (constantly false)} inc 1)))
    (is (= 2 (:value (wrap/wrap {:grab-if (constantly false)} inc (bucket/grab 1))))))
  (testing "standard: only the arguments it accepts are grabbed; any other plain value is refused"
    (is (= [nil] (:value (wrap/wrap {:grab-if nil?} vector nil))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: argument 2 is not a bucket"
                          (wrap/wrap {:grab-if nil?} vector nil 1))))
  (testing "standard: (constantly true) grabs buckets too, so f sees the bucket itself"
    (let [b (bucket/grab 1 :name "n")
          resp (wrap/wrap {:grab-if (constantly true)} (juxt :name :value) b)]
      (is (= ["n" 1] (:value resp)))
      (is (not= (:id b) (:id resp)))))
  (testing "standard: result keeps the first argument's :id/:name and merges :meta"
    (let [b1 (bucket/grab 1 :name "first" :meta {:a 1 :shared :b1})
          b2 (bucket/grab 2 :meta {:b 2 :shared :b2})
          resp (wrap/wrap add b1 b2)]
      (is (= (:id b1) (:id resp)))
      (is (= "first" (:name resp)))
      (is (= {:a 1 :b 2 :shared :b2} (:meta resp)))))
  (testing "standard: input logs come first, and nested depth continues from them"
    (let [l0 {:depth 2 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "before"}
          resp (wrap/wrap add (bucket/grab 1 :logs [l0]) (bucket/grab 2))]
      (is (= l0 (first (:logs resp))))
      (is (= [[2 "--> bucket.wrap-test/add"]
              [3 "args: [1 2]"]
              [3 "returning: 3"]
              [2 "<-- bucket.wrap-test/add"]]
             (rest (values+depths resp))))
      (is (= 2 (entry/next-depth (:logs resp))) "after the call, back at its depth")))
  (testing "standard: f may return a Bucket; its value, logs and meta are merged"
    (let [f (fn [x y] (bucket/grab (* x y) :meta {:op :mul} :logs (log/log [] "multiplying")))
          resp (wrap/wrap f (bucket/grab 3 :meta {:src :in}) (bucket/grab 4))]
      (is (= 12 (:value resp)))
      (is (= {:src :in :op :mul} (:meta resp)))
      (is (= [1 "multiplying"] (nth (values+depths resp) 2))
          "logs written inside f start at the trace depth")))
  (testing "standard: :meta controls how argument and returned meta combine"
    (let [b1 (bucket/grab 1 :meta {:a 1})
          b2 (bucket/grab 2 :meta {:b 2})
          f (fn [x y] (bucket/grab (+ x y) :meta {:c 3}))]
      (is (= {:a 1 :b 2 :c 3} (:meta (wrap/wrap f b1 b2))))
      (is (= {:a 1} (:meta (wrap/wrap {:meta-fn (fn [m & _] m)} f b1 b2))))))
  (testing "standard: exceptions become :error, keeping identity, meta and trace logs"
    (let [b1 (bucket/grab 1 :name "job" :meta {:user "bob"})
          resp (wrap/wrap boom b1 (bucket/grab 2))]
      (is (nil? (:value resp)))
      (is (= "explode" (:message (first (:errors resp)))))
      (is (= (:id b1) (:id resp)))
      (is (= "job" (:name resp)))
      (is (= {:user "bob"} (:meta resp)))
      (is (= ["--> bucket.wrap-test/boom" "args: [1 2]" "<-- bucket.wrap-test/boom"]
             (printed resp)))))
  (testing "standard: an error bucket returned by f becomes the result's error"
    (let [ex (Exception. "nope")
          resp (wrap/wrap (fn [_] (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "nope"}])) (bucket/grab 1))]
      (is (= [{:kind :reported :exception ex :message "nope"} {:kind :reported :message "nope"}] (:errors resp)))))
  (testing "standard: :throw-if any? lets exceptions propagate"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"explode"
                          (wrap/wrap {:throw-if any?} boom 1))))
  (testing "standard: wrapped calls made inside a wrapped fn nest beneath it"
    (let [resp (-> (wrap/wrap outer (bucket/grab 5))
                   (update :logs log/log "after"))]
      (is (= {:outer {:middle 33}} (:value resp)))
      (is (= [[0 "--> bucket.wrap-test/outer"]
              [1 "args: [5]"]
              [1 "--> bucket.wrap-test/middle"]
              [2 "args: [10]"]
              [2 "--> bucket.wrap-test/inner"]
              [3 "args: [11]"]
              [3 "inner printing 11"]
              [3 "inner log"]
              [3 "returning: 33"]
              [2 "<-- bucket.wrap-test/inner (bucket.wrap-test/middle)"]
              [2 "returning: {:middle 33}"]
              [1 "<-- bucket.wrap-test/middle (bucket.wrap-test/outer)"]
              [1 "returning: {:outer {:middle 33}}"]
              [0 "<-- bucket.wrap-test/outer"]
              [0 "after"]]
             (values+depths resp)))))
  (testing "standard: printed output is captured into logs at the trace depth"
    (let [resp (wrap/wrap plain-nested (bucket/grab 5))]
      (is (= 50 (:value resp)))
      (is (= [[0 "--> bucket.wrap-test/plain-nested"]
              [1 "args: [5]"]
              [1 "Level 1: Begin nested processing"]
              [1 "Level 2: Starting with 5"]
              [1 "Level 3: Processing 5"]
              [1 "Level 2: Got value 15"]
              [1 "Level 1: Intermediate value is 25"]
              [1 "Level 1: Final value is 50"]
              [1 "returning: 50"]
              [0 "<-- bucket.wrap-test/plain-nested"]]
             (values+depths resp)))))
  (testing "standard: println, pr, print and printf, one entry per line"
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
  (testing "standard: blank lines are dropped"
    (is (= ["a" "b"]
           (outputs ((wrap/wrap (fn [] (println "a") (println "") (println "  ") (println "b"))))))))
  (testing "standard: printed output is kept as f wrote it, secrets redacted, an :output entry of the call"
    (is (= [[:output "bucket.wrap-test/fn" "password=<redacted>"]]
           (->> (:logs ((wrap/wrap {:fn-name "bucket.wrap-test/fn"} (fn [] (println "password=secret123")))))
                (filter (fn [entry] (= :output (:kind entry))))
                (map (juxt :kind :fn :value))))))
  (testing "standard: output is in the call's body, before f's own logs"
    (let [own-log (fn [] (println "printed") (bucket/grab :ok :logs (log/log [] "own" :level :warning)))
          resp ((wrap/wrap own-log))]
      (is (= [[1 :info "printed"] [1 :warning "own"]]
             (->> (:logs resp)
                  (filter (fn [entry] (contains? #{:output nil} (:kind entry))))
                  (map (juxt :depth :level :value)))))))
  (testing "standard: after an argument's logs, one level deeper"
    (let [resp (wrap/wrap (fn [_] (println "printed")) (bucket/grab 1 :logs [{:depth 4 :time 0 :level :info :value "pre"}]))]
      (is (= [[4 "pre"] [5 "printed"]]
             (->> (printed-logs resp)
                  (filter (fn [entry] (contains? #{:output nil} (:kind entry))))
                  (map (juxt :depth :value)))))))
  (testing "standard: :capture-stdout? false leaves the output on the console"
    (is (= "out\n" (with-out-str ((wrap/wrap {:capture-stdout? false} (fn [] (println "out"))))))))
  (testing "standard: output printed from future and pmap is captured, because they convey bindings"
    (let [from-other-threads (fn []
                               (doall (pmap (fn [x] (println "pmap" x)) [1]))
                               @(future (println "future")))]
      (is (= ["pmap 1" "future"]
             (outputs ((wrap/wrap from-other-threads)))))))
  (testing "standard: the value is recorded between args and <--, at the args depth"
    (let [resp (wrap/wrap + (bucket/grab 1) (bucket/grab 2))
          logs (:logs resp)]
      (is (= ["--> clojure.core/+" "args: [1 2]" "returning: 3" "<-- clojure.core/+"]
             (printed resp)))
      (is (= (:depth (nth logs 1)) (:depth (nth logs 2))))))
  (let [cfg {:host "db.local" :conn-str "postgres://u@h/db" :opts {:conn-str "again" :retries 3}}
        args-line (fn [resp] (second (printed resp)))]
    (testing "standard: flagged keys are redacted at any depth, the rest of the line kept"
      (binding [secret/*secret-keys* #{:conn-str}]
        (is (= (str "args: [{:host \"db.local\",\n"
                    "        :conn-str <redacted>,\n"
                    "        :opts {:conn-str <redacted>, :retries 3}}\n"
                    "       7]")
               (args-line (wrap/wrap (fn [_ _] :ok) cfg 7))))))
    (testing "standard: flagged once, redacted from then on: printing later can't bring them back"
      (let [recorded (binding [secret/*secret-keys* #{:conn-str}] (wrap/wrap (fn [_] :ok) cfg))]
        (is (not (re-find #"postgres|again" (args-line recorded))))
        (is (re-find #"db\.local" (args-line recorded))))))
  (testing "standard: the body is one level deeper than the --> / <-- lines"
    (is (= [[0 "--> clojure.core/inc"] [1 "args: [1]"] [1 "returning: 2"] [0 "<-- clojure.core/inc"]]
           (values+depths (wrap/wrap inc 1)))))
  (testing "standard: wrap is monad.instrument/traced on the Bucket monad: the same lines, in bucket.wrap's layout"
    (let [traced-logs (->> ((instrument/traced bucket-monad/instance add) 1 2)
                           :logs
                           (map :value))
          wrapped-logs (->> (wrap/wrap add 1 2)
                            printed
                            (map str/trim))]
      (is (= traced-logs wrapped-logs))))
  (testing "standard: the --> and <-- entries carry a :call marker; a failed call says why"
    (let [nested (fn [x] (wrap/wrap boom x))
          resp (wrap/wrap {:fn-name "outer"} nested 1)]
      (is (= [{:event :enter :fn "outer"}
              {:event :enter :fn "bucket.wrap-test/boom"}
              {:event :exit :fn "bucket.wrap-test/boom" :error "ExceptionInfo: explode"}
              {:event :exit :fn "outer" :error "ExceptionInfo: explode"}]
             (keep :call (:logs resp))))))
  (let [returning (fn [lines] (filter (fn [message] (str/starts-with? message "returning: ")) lines))
        inner (wrap/wrap {:fn-name "inner"} (fn [x] [x x]))
        outer (wrap/wrap {:fn-name "outer"} (fn [x] (inner x)))]
    (testing "standard: a call handing up its nested call's value says so"
      (is (= ["returning: [1 1]" "returning: (passing previous result)"] (returning (printed (outer 1))))))
    (testing "standard: the log function can show it again"
      (is (= ["returning: [1 1]" "returning: [1 1]"]
             (->> (:logs (outer 1))
                  ((log/standard :note-passed? false))
                  (map :value)
                  returning))))
    (testing "standard: a var's :bucket/show-return picks what the line shows, as wrap-ns passes it"
      (is (= ["returning: 2"] (returning (printed (wrap/wrap #'counted-pair 1))))))
    (testing "standard: and so does a function's"
      (is (= ["returning: 2"] (returning (printed (wrap/wrap (with-meta (fn [x] [x x]) {:bucket/show-return count}) 1))))))
    (testing "edge: a view that throws: the line says so, the call succeeds"
      (let [result (wrap/wrap (with-meta (fn [x] (inc x)) {:bucket/show-return (fn [_] (throw (ex-info "no" {})))}) 1)]
        (is (= 2 (:value result)))
        (is (empty? (:errors result)))
        (is (= ["returning: <could not be logged: ExceptionInfo>"] (returning (printed result)))))))
  (testing "standard: by default f gets a marked argument still marked: nothing to leak"
    (let [b (wrap/wrap check-password "ann" (secret/mark "hunter2"))]
      (is (false? (:value b)))
      (is (some #{"args: [\"ann\" <redacted>]"} (texts b)))))
  (testing "standard: secret/reveal gets the text where it is used"
    (is (true? (:value (wrap/wrap (fn [user pw] (check-password user (secret/reveal pw)))
                                  "ann" (secret/mark "hunter2"))))))
  (testing "standard: :unwrap-secrets? true: an ordinary function gets the real value; the args: line stays redacted"
    (let [b (wrap-unwrapping check-password "ann" (secret/mark "hunter2"))]
      (is (true? (:value b)))
      (is (some #{"args: [\"ann\" <redacted>]"} (texts b)))))
  (testing "edge: with a :grab-if that accepts nothing, non-bucket arguments raise a helpful error"
    (let [e (try (wrap/wrap {:grab-if (constantly false)} add (bucket/grab 1) 2) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (= 1 (:index (ex-data e))))
      (is (str/includes? (ex-message e) "bucket/grab"))
      (is (str/includes? (ex-message e) "or pass a :grab-if that accepts them"))))
  (testing "edge: a map argument is an argument, never options"
    (is (= 1 (:value (wrap/wrap count {:a 1}))))
    (is (= 1 (:value (wrap/wrap {} {:a 1} :a))) "a map as the function needs options in front"))
  (testing "edge: a failed bucket argument still short-circuits"
    (is (bucket/failed? (wrap/wrap inc (bucket/grab nil :errors ["x"])))))
  (testing "edge: a :grab-if that isn't a function, and missing functions, throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: :grab-if must be a function of an argument, such as nil\?, got clojure.lang.Keyword"
                          (wrap/wrap {:grab-if :sometimes} inc 1)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: expected a function after the options map"
                          (wrap/wrap {:fn-name "f"} 1 2))))
  (testing "edge: buckets derived from one another don't duplicate shared logs"
    (let [b1 (wrap/wrap add (bucket/grab 1) (bucket/grab 1))
          b2 (bucket/pass b1 (fn [x] (wrap/wrap add (bucket/grab x) (bucket/grab 10))))
          resp (wrap/wrap add b1 b2)]
      (is (= 14 (:value resp)))
      (is (= ["args: [1 1]" "args: [2 10]" "args: [2 12]"]
             (filter (fn [x] (str/starts-with? x "args")) (printed resp))))
      (is (= [0 1 1 0 0 1 1 0 0 1 1 0] (map :depth (:logs resp)))
          "sequential calls stay at the same level")))
  (testing "edge: every failed argument's errors are returned, tagged with their bucket"
    (let [b1 (bucket/grab 1 :errors [{:message "first failed"}])
          b2 (bucket/grab 2 :errors [{:message "second failed"}])
          resp (wrap/wrap add b1 b2)]
      (is (= ["first failed" "second failed"] (map :message (:errors resp))))
      (is (= [nil (:id b2)] (map :bucket (:errors resp)))
          "the first argument's errors belong to the result; others record their origin")
      (is (= (:id b1) (:id resp)))))
  (testing "edge: a misspelled option throws with a suggestion"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :throw-if\?"
                          (wrap/wrap {:throw-iff any?} add (bucket/grab 1) (bucket/grab 2)))))
  (testing "edge: :catch-error? is now :throw-if"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :catch-error\?"
                          (wrap/wrap {:catch-error? false} add 1 2))))
  (testing "edge: the logging options are gone: printing decides what is shown"
    (doseq [option [:log-args? :log-return? :log-function? :log-limits :args-limits :return-limits
                    :check-secrets? :secret-keys :show-return :note-passed? :log-skip?]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option"
                            (wrap/wrap {option false} add 1 2)))))
  (testing "edge: f is not called when an argument already carries an error"
    (let [ex (Exception. "earlier")
          resp (wrap/wrap add-three
                          (bucket/grab 1)
                          (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "earlier"}])
                          (bucket/grab 3))]
      (is (= [{:kind :reported :exception ex :message "earlier"} {:kind :reported :message "earlier"}]
             (map (fn [x] (dissoc x :bucket)) (:errors resp))))
      (is (nil? (:value resp)) "no value: f never returned one")
      (is (= [[:warning "skipped wrap bucket.wrap-test/add-three: the bucket has 2 errors"]]
             (map (juxt :level :value) (:logs resp)))
          "no trace logs (no --> line): the call never ran, only the skip")
      (is (= [[:skip "bucket.wrap-test/add-three"]] (map (juxt :kind :fn) (:logs resp))))))
  (testing "edge: an inner failure surfaces as the outer result's error"
    (let [f (fn [x] (bucket/pass (wrap/wrap boom (bucket/grab x))
                                 (fn [_] (bucket/grab :unreachable))))
          resp (wrap/wrap f (bucket/grab 1))]
      (is (nil? (:value resp)))
      (is (= ["explode"] (map :message (:errors resp))))))
  (testing "edge: *err* is not captured: it stays where it was"
    (let [err (java.io.StringWriter.)
          to-stderr (fn [] (binding [*out* *err*] (println "careful!")))
          resp (binding [*err* err] ((wrap/wrap to-stderr)))]
      (is (empty? (outputs resp)))
      (is (= "careful!\n" (str err)))))
  (testing "edge: large values are pretty-printed with continuation lines aligned"
    (let [v (into (sorted-map) (map (fn [i] [(keyword (str "item-" i)) (apply str (repeat 10 i))]) (range 8)))
          line (nth (printed (wrap/wrap identity (bucket/grab v))) 2)]
      (is (re-find #"^returning: \{:item-0 \"0000000000\",\n            :item-1" line))))
  (testing "edge: secrets are redacted, the rest of the value kept"
    (let [line (fn [v] (nth (printed (wrap/wrap identity (bucket/grab v))) 2))]
      (is (= "returning: {:user \"ann\", :pw <redacted>}" (line {:user "ann" :pw "x"})))
      (binding [secret/*secret-keys* #{:conn}]
        (is (= "returning: {:conn <redacted>}" (line {:conn "postgres://u@h/db"}))))
      (is (= "returning: <redacted>" (line (secret/mark "t0k"))))))
  (testing "edge: nothing is recorded when the call failed"
    (let [resp ((wrap/wrap (fn [] (throw (ex-info "boom" {})))))]
      (is (not-any? (fn [entry] (= :return (:kind entry))) (:logs resp)))))
  (testing "edge: what looks like a secret is redacted when recorded, the rest kept"
    (let [resp (wrap/wrap (fn [& _] :ok) "user" "password=hunter2" {:api-key "k" :host "db"} :token "t")]
      (is (= [["user" "password=<redacted>" {:api-key '<redacted> :host "db"} :token '<redacted>]]
             (keep (fn [entry] (when (= :args (:kind entry)) (:value entry))) (:logs resp))))
      (is (not (re-find #"hunter2|\"k\"|\"t\"" (pr-str (:logs resp))))
          "the bucket's own logs never hold them")))
  (testing "edge: :spacing is a print option now, not a wrap option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spacing"
                          (wrap/wrap {:spacing 2} inc 1))))
  (testing "edge: a function returning or keeping a marked value keeps it marked"
    (let [b (wrap/wrap (fn [p] {:token p}) (secret/mark "hunter2"))]
      (is (secret/secret? (:token (:value b))))
      (is (not (str/includes? (pr-str (:value b)) "hunter2")))))
  (testing "edge: :unwrap-secrets? is checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":unwrap-secrets\? must be true or false, got :yes"
                          (misusing (fn [] (wrap/wrap {:unwrap-secrets? :yes} identity 1))))))
  (testing "edge: :unwrap-secrets? true unwraps at any depth of maps, vectors, sets and lists"
    (let [b (wrap-unwrapping (fn [cfg] (check-password (:user cfg) (first (:pws cfg))))
                             {:user "ann" :pws [(secret/mark "hunter2")]})]
      (is (true? (:value b)))))
  (testing "edge: :unwrap-secrets? true leaves lazy sequences alone (not realized, not unwrapped)"
    (let [xs (map identity [(secret/mark "hunter2")])
          b (wrap-unwrapping (fn [x] (identical? xs x)) xs)]
      (is (true? (:value b)))))
  (let [pw (secret/mark "hunter2")]
    (testing "edge: unwrapped secrets are hidden from printed output"
      (let [b (wrap-unwrapping (fn [p] (println "logging in with" p "and" (str p "!"))) pw)]
        (is (some #{"logging in with <redacted> and <redacted>!"} (texts b)))
        (is (not (leaks? b)))))
    (testing "edge: unwrapped secrets are hidden from the returning: line (the value itself is the function's result)"
      (let [b (wrap-unwrapping identity pw)]
        (is (some #{"returning: <redacted>"} (texts b)))
        (is (= "hunter2" (:value b)))))
    (testing "edge: long secrets aren't cut before hiding, so no prefix survives"
      (let [long-pw (apply str (repeat 300 "k"))
            b (wrap/wrap (fn [p] {:token p}) (secret/mark long-pw))]
        (is (not-any? (fn [x] (str/includes? x "kkkk")) (texts b)))))
    (testing "edge: unwrapped secrets are hidden in nested wrap calls that receive the plain value"
      (let [b (wrap-unwrapping (fn [p] (wrap/wrap check-password "ann" p)) pw)]
        (is (true? (:value b)))
        (is (some #{"args: [\"ann\" <redacted>]"} (texts b)))
        (is (not (leaks? b)))))
    (testing "edge: unwrapped secrets are hidden from errors: message, data, ex-data and stack trace"
      (let [b (wrap-unwrapping (fn [p] (throw (ex-info (str "bad password " p) {:pw p}))) pw)
            e (first (:errors b))
            printed (with-out-str (bucket/print b :out :stdout))]
        (is (bucket/failed? b))
        (is (= "bad password <redacted>" (:message e)))
        (is (= {:pw '<redacted>} (error-entry/exception-data e (:exception e))))
        (is (not (str/includes? (error-entry/stacktrace e) "hunter2")))
        (is (not (str/includes? (serialize/serialize-to-edn b) "hunter2")))
        (is (not (str/includes? (serialize/serialize-to-json b) "hunter2")))
        (is (not (str/includes? (error-print/errors-text (:errors b)) "hunter2")))
        (is (not (str/includes? printed "hunter2")))))
    (testing "edge: short secrets are hidden only as whole values"
      (let [b (wrap-unwrapping (fn [p] (println "pin" p "in about") p) (secret/mark "ab"))]
        (is (some #{"pin ab in about"} (texts b)))
        (is (some #{"returning: <redacted>"} (texts b)))))
    (testing "edge: nothing is hidden after the call"
      (wrap-unwrapping identity pw)
      (is (= ["hunter2"] (texts (log/log (bucket/grab 1) "hunter2")))))))

(deftest wrap-ns
  (testing "standard: a map from each public function's name to the function, wrapped"
    (let [string-steps (wrap/wrap-ns 'clojure.string)
          resp ((:upper-case string-steps) "pear")]
      (is (= "PEAR" (:value resp)))
      (is (= ["--> clojure.string/upper-case" "args: [\"pear\"]" "returning: \"PEAR\"" "<-- clojure.string/upper-case"]
             (printed resp)))))
  (testing "standard: options apply to every function"
    (is (thrown? NullPointerException
                 ((:upper-case (wrap/wrap-ns {:throw-if any?} 'clojure.string)) nil))))
  (testing "standard: the namespace itself is unchanged"
    (wrap/wrap-ns 'bucket.wrap-test)
    (is (= 3 (add 1 2))))
  (testing "standard: a step for pass"
    (is (= 2 (:value (bucket/pass (bucket/grab 1) (:add-one (wrap/wrap-ns 'bucket.wrap-test)))))))
  (testing "standard: it calls through the var, so a later redefinition is used"
    (let [steps (wrap/wrap-ns 'bucket.wrap-test)]
      (with-redefs [add-one (fn [x] (+ x 100))]
        (is (= 101 (:value ((:add-one steps) 1)))))))
  (testing "edge: misuse throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap-ns: expected a namespace name"
                          (misusing (fn [] (wrap/wrap-ns "clojure.string")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option"
                          (wrap/wrap-ns {:log-arg? false} 'clojure.string)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no namespace not.loaded is loaded"
                          (wrap/wrap-ns 'not.loaded)))))

(deftest trace!
  (testing "standard: outside fill, nothing changes"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (is (= "total=6" (report [1 2 3])))
    (is (= 6 (total [1 2 3]))))
  (testing "standard: inside fill, the calls are recorded and the value is the function's"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (let [b (bucket/fill (fn [] (report [1 2 3])))]
      (is (bucket/bucket? b))
      (is (= "total=6" (:value b)))
      (is (= [[0 "--> bucket.wrap-test/report"]
              [1 "args: [[1 2 3]]"]
              [1 "--> bucket.wrap-test/total"]
              [2 "args: [[1 2 3]]"]
              [2 "returning: 6"]
              [1 "<-- bucket.wrap-test/total (bucket.wrap-test/report)"]
              [1 "returning: \"total=6\""]
              [0 "<-- bucket.wrap-test/report"]]
             (lines b)))))
  (testing "standard: recursion through the var is traced"
    (wrap/untrace!)
    (bucket/trace! #'fact)
    (let [b (bucket/fill (fn [] (fact 3)))]
      (is (= 6 (:value b)))
      (is (= [0 1 2] (distinct (map first (filter (fn [x] (str/starts-with? (second x) "-->")) (lines b))))))))
  (testing "standard: namespaces, idempotence and undo"
    (let [added (bucket/trace! 'bucket.wrap-test)]
      (is (some #{#'total} added))
      (is (not (some #{#'a-macro} added)) "macros are skipped")
      (is (= [] (bucket/trace! #'total)) "already traced")
      (is (contains? (trace/traced-vars) #'fact))
      (bucket/untrace!)
      (is (empty? (trace/traced-vars)))
      (is (= 6 (total [1 2 3])))))
  (testing "standard: traced functions keep their name"
    (wrap/untrace!)
    (bucket/trace! #'total)
    (is (= "bucket.wrap-test/total" (format/fn-name total))
        "wrap and the <-- lines name a traced function after its var"))
  (testing "edge: with-tracing restores only what it added"
    (wrap/untrace!)
    (bucket/trace! #'report)
    (let [b (bucket/with-tracing [#'total #'report]
              (fn [] (bucket/fill (fn [] (report [1])))))]
      (is (= 8 (count (:logs b)))))
    (is (= #{#'report} (trace/traced-vars))))
  (testing "edge: things that can't be traced"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be traced"
                          (bucket/trace! #'a-macro)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't trace bucket"
                          (bucket/trace! 'bucket)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be traced"
                          (bucket/trace! #'clojure.core/map)))))

(deftest untrace!
  (testing "standard: with no targets, every traced var, returned"
    (wrap/untrace!)
    (wrap/trace! #'total #'report)
    (is (= #{#'total #'report} (set (wrap/untrace!))))
    (is (empty? (trace/traced-vars))))
  (testing "standard: only the targets given"
    (wrap/untrace!)
    (wrap/trace! #'total #'report)
    (is (= [#'total] (wrap/untrace! #'total)))
    (is (= #{#'report} (trace/traced-vars))))
  (testing "standard: a namespace's traced vars"
    (wrap/untrace!)
    (wrap/trace! #'total)
    (is (= [#'total] (wrap/untrace! 'bucket.wrap-test))))
  (testing "edge: nothing traced: nothing to undo"
    (wrap/untrace!)
    (is (= [] (wrap/untrace!)))
    (is (= [] (wrap/untrace! #'total)))))

(deftest with-tracing
  (testing "standard: traced while the thunk runs, untraced after; its value returned"
    (wrap/untrace!)
    (let [b (wrap/with-tracing [#'total] (fn [] (wrap/fill total [1 2])))]
      (is (= 3 (:value b)))
      (is (= "--> bucket.wrap-test/total" (first (printed b)))))
    (is (empty? (trace/traced-vars))))
  (testing "edge: untraced even when the thunk throws"
    (wrap/untrace!)
    (is (thrown? clojure.lang.ExceptionInfo (wrap/with-tracing [#'risky] (fn [] (risky -1)))))
    (is (empty? (trace/traced-vars))))
  (testing "edge: what was traced before stays traced"
    (wrap/untrace!)
    (wrap/trace! #'report)
    (wrap/with-tracing [#'total #'report] (fn [] nil))
    (is (= #{#'report} (trace/traced-vars))))
  (testing "edge: a thunk is checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"with-tracing: expected a function"
                          (misusing (fn [] (wrap/with-tracing [#'total] 3)))))))

(deftest fill
  (testing "standard: an exception caught by the code itself behaves as before, and the trace shows it"
    (wrap/untrace!)
    (bucket/trace! #'risky #'safe)
    (let [b (bucket/fill (fn [] (safe -1)))]
      (is (= 0 (:value b)))
      (is (not (bucket/failed? b)))
      (is (some #{[2 "threw ExceptionInfo: negative"]} (lines b)))
      (is (some #{[1 "<-- bucket.wrap-test/risky (bucket.wrap-test/safe, threw)"]} (lines b))
          "the <-- line is at the call's depth; what was thrown is in its body")
      (is (some #{[1 "returning: 0"]} (lines b)))))
  (testing "standard: an exception that escapes the body becomes the bucket's error, recorded once"
    (wrap/untrace!)
    (bucket/trace! #'risky #'safe)
    (let [b (bucket/fill (fn [] (risky -1)))]
      (is (bucket/failed? b))
      (is (= "negative" (:message (first (:errors b)))))
      (is (= 1 (count (filter (fn [x] (str/starts-with? (second x) "threw")) (lines b)))))))
  (testing "standard: printed output is captured at the caller's depth"
    (wrap/untrace!)
    (bucket/trace! #'chatty #'total #'parallel)
    (let [b (bucket/fill (fn [] (chatty 1) (println "done")))]
      (is (some #{[1 "working on 1"]} (lines b)))
      (is (some #{[0 "done"]} (lines b)))))
  (testing "standard: calls made through pmap and future are recorded"
    (wrap/untrace!)
    (bucket/trace! #'chatty #'total #'parallel)
    (let [b (bucket/fill (fn [] (parallel [[1 2] [3]]) @(future (total [4]))))]
      (is (= 3 (count (filter #{"--> bucket.wrap-test/total"} (map second (lines b))))))))
  (testing "standard: the name and meta of the bucket"
    (wrap/untrace!)
    (bucket/trace! #'total #'login)
    (let [b (bucket/fill {:name "job" :meta {:run 1}} (fn [] (total (vec (range 10)))))]
      (is (= ["job" {:run 1}] [(:name b) (:meta b)]))))
  (testing "standard: secrets are redacted when recorded"
    (wrap/untrace!)
    (bucket/trace! #'total #'login)
    (let [b (bucket/fill (fn [] (login {:user "ann" :pw "x"})))]
      (is (some #{[1 "args: [{:user \"ann\", :pw <redacted>}]"]} (lines b)))
      (is (not (re-find #"\"x\"" (pr-str (:logs b)))))))
  (testing "standard: f and args, like apply"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (let [b (bucket/fill report [1 2 3])]
      (is (= "total=6" (:value b)))
      (is (= [0 "--> bucket.wrap-test/report"] (first (lines b))))))
  (testing "standard: options first, then f and args"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (let [b (bucket/fill {:name "job"} total [1 2])]
      (is (= ["job" 3] [(:name b) (:value b)]))))
  (testing "standard: :meta is the new bucket's meta"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (is (= {:source :legacy} (:meta (bucket/fill {:meta {:source :legacy}} total [1 2])))))
  (testing "standard: a var can be filled"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (is (= 3 (:value (bucket/fill #'total [1 2])))))
  (testing "standard: a thunk is the zero-argument case"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (is (= "total=6" (:value (bucket/fill (fn [] (report [1 2 3])))))))
  (testing "standard: (partial fill f) is a step"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (let [step (partial bucket/fill total)]
      (is (= 3 (:value (bucket/pass (bucket/grab [1 2]) step))))
      (is (= [3 7] (:value (bucket/gather-with step [[1 2] [3 4]]))))
      (is (= 4 (:value ((bucket/brigade step (fn [n] (bucket/grab (inc n)))) [1 2]))))))
  (testing "standard: an exception from f becomes the bucket's error"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (is (bucket/failed? (bucket/fill risky -1))))
  (testing "standard: meta is a map"
    (is (= {:a 1} (:meta (wrap/fill {:meta {:a 1}} (fn [] 1)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :meta must be a map"
                          (wrap/fill {:meta :merge} (fn [] 1)))))
  (testing "standard: the --> and <-- entries of traced calls carry a :call marker; a throw says what"
    (wrap/untrace!)
    (bucket/trace! #'risky #'safe)
    (let [b (bucket/fill (fn [] (safe -1)))]
      (is (= [{:event :enter :fn "bucket.wrap-test/safe"}
              {:event :enter :fn "bucket.wrap-test/risky"}
              {:event :exit :fn "bucket.wrap-test/risky" :error "ExceptionInfo: negative"}
              {:event :exit :fn "bucket.wrap-test/safe"}]
             (keep :call (:logs b))))))
  (testing "standard: a call that only hands up its last call's value says so"
    (wrap/untrace!)
    (wrap/trace! #'pair #'hand-pair #'pair-size #'safe #'risky #'after-a-throw)
    (is (= [[0 "--> bucket.wrap-test/pair-size"]
            [1 "args: [1]"]
            [1 "--> bucket.wrap-test/hand-pair"]
            [2 "args: [1]"]
            [2 "--> bucket.wrap-test/pair"]
            [3 "args: [1]"]
            [3 "returning: [1 1]"]
            [2 "<-- bucket.wrap-test/pair (bucket.wrap-test/hand-pair)"]
            [2 "returning: (passing previous result)"]
            [1 "<-- bucket.wrap-test/hand-pair (bucket.wrap-test/pair-size)"]
            [1 "returning: 2"]
            [0 "<-- bucket.wrap-test/pair-size"]]
           (lines (wrap/fill pair-size 1)))))
  (testing "standard: the log function can show it again"
    (wrap/untrace!)
    (wrap/trace! #'pair #'hand-pair #'pair-size #'safe #'risky #'after-a-throw)
    (is (= 2 (->> (wrap/fill hand-pair 1)
                  :logs
                  ((log/standard :note-passed? false))
                  (filter (fn [entry] (= "returning: [1 1]" (:value entry))))
                  count))))
  (testing "standard: the var's :bucket/show-return"
    (wrap/untrace!)
    (wrap/trace! #'pair #'viewed-pair)
    (is (some #{[1 "returning: 2"]} (lines (wrap/fill viewed-pair 1)))))
  (testing "standard: others show their value"
    (wrap/untrace!)
    (wrap/trace! #'pair #'viewed-pair)
    (is (some #{[1 "returning: [1 1]"]} (lines (wrap/fill pair 1)))))
  (testing "standard: a step's own lines inside its call, then returning: its value"
    (wrap/untrace!)
    (bucket/trace! #'checked #'refused #'noted)
    (let [chain (fn [] (-> (bucket/grab 1) (bucket/pass checked) (bucket/pass refused)))
          filled (bucket/fill chain)]
      (is (= [[0 "--> bucket.wrap-test/checked"]
              [1 "args: [1]"]
              [1 "checked 1"]
              [1 "returning: 1"]
              [0 "<-- bucket.wrap-test/checked"]
              [0 "--> bucket.wrap-test/refused"]
              [1 "args: [1]"]
              [0 "<-- bucket.wrap-test/refused"]]
             (lines filled)))
      (is (= (lines filled)
             (lines (-> (bucket/grab 1) (bucket/pass (wrap/wrap checked)) (bucket/pass (wrap/wrap refused)))))
          "the same lines as wrap")
      (is (= {:event :exit :fn "bucket.wrap-test/refused" :error "refused 1"}
             (:call (last (:logs filled))))
          "the <-- line names the new errors")))
  (testing "standard: fill pours in the bucket f returns: its value and errors, not a bucket in a bucket"
    (wrap/untrace!)
    (bucket/trace! #'checked #'refused #'noted)
    (let [filled (bucket/fill (fn [] (bucket/pass (bucket/grab 1) refused)))]
      (is (nil? (:value filled)))
      (is (= ["refused 1"] (map :message (:errors filled)))))
    (let [filled (bucket/fill {:name "job"} (fn [] (bucket/grab 2 :meta {:m 1})))]
      (is (= [2 "job" {:m 1}] ((juxt :value :name :meta) filled)))))
  (testing "standard: lines already in the bucket given stay first"
    (wrap/untrace!)
    (bucket/trace! #'checked #'refused #'noted)
    (is (= [[0 "first"]
            [0 "--> bucket.wrap-test/noted"]
            [1 "noted"]
            [0 "<-- bucket.wrap-test/noted"]]
           (->> (bucket/fill (fn [] (-> (bucket/grab 1) (log/info "first") noted)))
                lines
                (remove (fn [[_ text]] (or (str/starts-with? text "args:") (str/starts-with? text "returning:"))))))))
  (testing "standard: :throw-if lets the exceptions it accepts through"
    (let [boom (fn [kind] (throw (ex-info "boom" {:kind kind})))]
      (is (bucket/failed? (bucket/fill boom :minor)) ":catch by default")
      (is (thrown? clojure.lang.ExceptionInfo (bucket/fill {:throw-if any?} boom :minor)))
      (let [fatal? (fn [e] (= :fatal (:kind (ex-data e))))]
        (is (thrown? clojure.lang.ExceptionInfo (bucket/fill {:throw-if fatal?} boom :fatal)))
        (is (bucket/failed? (bucket/fill {:throw-if fatal?} boom :minor))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :throw-if must be a function"
                            (bucket/fill {:throw-if :fatal?} boom :minor)))))
  (testing "edge: outside fill the exception is thrown as usual"
    (wrap/untrace!)
    (bucket/trace! #'risky #'safe)
    (is (thrown? clojure.lang.ExceptionInfo (risky -1))))
  (testing "edge: a raw thread isn't traced, but still works"
    (wrap/untrace!)
    (bucket/trace! #'chatty #'total #'parallel)
    (let [p (promise)
          b (bucket/fill (fn [] (doto (Thread. (fn [] (deliver p (total [5])))) .start .join) @p))]
      (is (= 5 (:value b)))
      (is (empty? (filter #{"--> bucket.wrap-test/total"} (map second (lines b)))))))
  (testing "edge: unknown options throw; the logging ones are the log function's now"
    (wrap/untrace!)
    (bucket/trace! #'total #'login)
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :capture-stdout\?"
                          (misusing (fn [] (bucket/fill {:capture-stdot? false} (fn [] 1))))))
    (doseq [option [:log-limits :args-limits :return-limits :secret-keys :check-secrets?
                    :log-return? :show-return :note-passed?]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option"
                            (misusing (fn [] (bucket/fill {option false} (fn [] 1))))))))
  (testing "edge: passing a call's result instead of the function throws"
    (wrap/untrace!)
    (bucket/trace! #'total #'login)
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: expected a function to call, e.g. \(fill f x\)"
                          (misusing (fn [] (bucket/fill (+ 1 2))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got clojure.lang.PersistentArrayMap \(a map comes first only as options\)"
                          (misusing (fn [] (bucket/fill {:name "x"} {:total 6})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: expected a function to call.*got java.lang.String"
                          (misusing (fn [] (bucket/fill (report [1 2 3]))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"with-tracing: expected a function"
                          (misusing (fn [] (bucket/with-tracing [#'total] (+ 1 2)))))))
  (testing "edge: nil options are no options"
    (wrap/untrace!)
    (bucket/trace! #'total #'report)
    (is (= 3 (:value #_{:clj-kondo/ignore [:type-mismatch]} (bucket/fill nil total [1 2])))))
  (testing "edge: after a nested call threw, the value is shown"
    (wrap/untrace!)
    (wrap/trace! #'pair #'hand-pair #'pair-size #'safe #'risky #'after-a-throw)
    (is (some #{[1 "returning: [1 1]"]} (lines (wrap/fill after-a-throw 1)))))
  (testing "edge: a view that throws: the line says so, the value stays"
    (wrap/untrace!)
    (wrap/trace! #'thrown-view-pair)
    (let [filled (wrap/fill thrown-view-pair 1)]
      (is (= [1 1] (:value filled)))
      (is (some #{[1 "returning: <could not be logged: ExceptionInfo>"]} (lines filled)))))
  (testing "edge: outside fill, a traced step returns what it returned"
    (wrap/untrace!)
    (bucket/trace! #'checked #'refused #'noted)
    (is (= [[0 "checked 1"]] (lines (checked 1))))))
