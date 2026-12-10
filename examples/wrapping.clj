;; Run from the repo root:  clojure -M examples/wrapping.clj
;;
;; What can `grab`, `bucketize` and `wrap` do for ordinary functions that know
;; nothing about buckets (clojure.core, Java methods, legacy code)? Each case
;; runs for real and the output is written to examples/wrapping.md. A `:check`
;; returning a string flags behaviour that looks wrong.

(ns wrapping
  (:require [bucket :as b]
            [bucket.log.secret :as secret]
            [bucket.wrap :refer [wrap]]
            [clojure.java.shell :as sh]
            [clojure.string :as str]))

(load-file "examples/harness.clj")
(refer 'harness)

;;; --------------------------------------------------------------- fixtures

(defn values [bk] (mapv :value (:logs bk)))

(defn in-fresh-jvm
  "Run `code` in a separate JVM with a hard time limit, for experiments that
   may never finish (a runaway thread can't be stopped inside this one)."
  [seconds code]
  (let [{:keys [exit out]} (sh/sh "timeout" (str seconds) "clojure" "-M" "-e"
                                  (str "(require '[bucket :as b] '[bucket.wrap :refer [wrap]] 'bucket.spouts.print)"
                                       code
                                       "(System/exit 0)"))]
    {:result (if (= 124 exit) (str "still running after " seconds " s, killed") (str/trim out))}))

(defn chatty-total
  "Legacy-style function: does its work and talks about it on stdout."
  [prices]
  (println "summing" (count prices) "prices")
  (let [t (reduce + prices)]
    (println "total is" t)
    t))

(defn array-map-of [ks vs] (apply array-map (interleave ks vs)))

(defn check-password [user pw] (and (= user "ann") (= pw "hunter2")))

(defn area [w h & {:keys [unit] :or {unit "m2"}}] (str (* w h) " " unit))

(def attempts (atom 0))

(defn flaky-fetch
  "Fails twice, then succeeds."
  [id]
  (if (< (swap! attempts inc) 3)
    (throw (ex-info "timeout talking to api" {:attempt @attempts}))
    {:id id :name "Ann"}))

(defn total [xs] (reduce + xs))
(defn report [xs] (str "total=" (total xs)))

(defn us-per-call [n f]
  (dotimes [_ 2000] (f))
  (let [start (System/nanoTime)]
    (dotimes [_ n] (f))
    (/ (Math/round (/ (- (System/nanoTime) start) n 10.0)) 100.0)))

;;; ----------------------------------------------------- 1. lifting functions

(reset! section "1. Lifting ordinary functions")

(uc "wrap a clojure.core function with several arguments"
    :expect "`+` gets the values; the result is a bucket with a trace of the call."
    :code (wrap + 1 2 3))

(uc "plain values as arguments"
    :expect "plain arguments are grabbed for you; buckets pass through; `:never` and `:always` change that."
    :code (let [safe-div (wrap /)]
            (multi :plain (wrap / 10 4)
                   :reusable (safe-div 1 0)
                   :mixed (wrap str "id-" (b/grab 7 :name "order-7"))
                   :map-argument (wrap count {:a 1 :b 2})
                   :always (wrap {:grab-args :always} (juxt :name :value) (b/grab 7 :name "order-7")))))

(uc "plain values with :grab-args :never"
    :expect "a clear error, for code that wants to insist on buckets."
    :code (wrap {:grab-args :never} inc 1))

(uc "wrap vs bucketize on the same function"
    :expect "the same value; `bucketize` adds no logs, `wrap` adds the trace."
    :code (multi :bucketize ((b/bucketize str/upper-case) "hello")
                 :wrap (wrap str/upper-case "hello")))

(uc "things that act like functions"
    :expect "keywords, maps, sets, Java static and instance methods (Clojure 1.12 method values) all work."
    :code (into (sorted-map)
                {:keyword (:value (wrap :tier {:tier :pro}))
                 :map (:value (wrap {} {:a 1 :b 2} :b))
                 :set (:value (wrap #{:admin} :admin))
                 :static-method (:value (wrap Math/abs -3))
                 :instance-method (:value (wrap String/.toUpperCase "hi"))}))

(uc "the names traces give functions"
    :expect "a readable name for each: `clojure.core//`, `Math/abs`, `String/.toUpperCase`; anonymous ones show where they were made (`clojure.core/comp/fn`), or `ns/fn` at the top level."
    :code (array-map-of ["/" "Math/abs" "String/.toUpperCase" "inc" "(comp inc inc)" "(partial + 1)" "(fn [x] (inc x))"]
                        (map (fn [f] (subs (first (values (wrap f 1))) 4))
                             [/ Math/abs String/.toUpperCase inc (comp inc inc) (partial + 1) (fn [x] (inc x))]))
    :check (fn [{:keys [value]}]
             (let [expected {"/" "clojure.core//" "Math/abs" "Math/abs" "String/.toUpperCase" "String/.toUpperCase"
                             "inc" "clojure.core/inc" "(comp inc inc)" "clojure.core/comp/fn"
                             "(partial + 1)" "clojure.core/partial/fn" "(fn [x] (inc x))" "wrapping/fn"}
                   bad (remove (fn [x] (= (get expected x) (get value x))) (keys expected))]
               (when (seq bad) (str "unexpected names for " (str/join ", " bad) ".")))))

(uc "naming a function yourself"
    :expect "`:fn-name` sets the name in the trace and in skip warnings."
    :code (multi :traced (wrap {:fn-name "absolute value"} Math/abs -3)
                 :skipped (wrap {:fn-name "absolute value"} Math/abs (b/fail (b/grab -3) "no input"))))

(uc "a zero-argument function"
    :expect "`((wrap f))` calls it with no arguments."
    :code ((wrap (constantly 42))))

(uc "keep wrapped versions of functions around"
    :expect "define them once, then call them like the originals; they return buckets."
    :code (let [safe-div (wrap /)
                safe-parse (wrap parse-long)]
            (multi :ok (safe-div 10 4)
                   :failure (safe-div 1 0)
                   :nil-result (safe-parse "abc"))))

(uc "keyword-argument functions"
    :expect "keyword arguments are passed like any others; a trailing map works too (Clojure 1.11+)."
    :code (multi :positional-kwargs (wrap area 2 3 :unit "cm2")
                 :trailing-map (wrap area 2 3 {:unit "ft2"})))

(uc "a function that returns a bucket"
    :expect "the returned bucket is absorbed: its value, logs and meta are merged into the result."
    :code (wrap (fn [x] (b/grab (* 2 x) :meta {:doubled true}
                                :logs (bucket.log/log [] "inner note")))
                21))

;;; ---------------------------------------------------------- 2. errors

(reset! section "2. Errors become values")

(uc "an exception thrown by Java code"
    :expect "the exception is in `:errors`; nothing is thrown."
    :code (wrap Integer/parseInt "12x"))

(uc "ex-info data is kept"
    :expect "the ex-data stays available on the error entry."
    :code (let [r (wrap (fn [amount] (throw (ex-info "card declined" {:amount amount :code :insufficient})))
                        30)]
            (ex-data (:exception (first (:errors r))))))

(uc "a :pre condition fails"
    :expect "the AssertionError becomes an error like any other exception, since :pre/:post and `assert` are common in ordinary code."
    :code (wrap (fn [qty] {:pre [(pos? qty)]} (* qty 10)) -1)
    :check (fn [{:keys [thrown]}]
             (when thrown
               (str "`" (.getSimpleName (class thrown)) "` escapes `wrap`: catch-error only catches `Exception`, and AssertionError is an `Error`."))))

(uc "runaway recursion"
    :expect "the StackOverflowError becomes an error: once the stack unwinds the JVM is fine."
    :code (wrap (fn r [n] (inc (r n))) 1)
    :check (fn [{:keys [thrown]}]
             (when thrown
               "StackOverflowError escapes `wrap`.")))

(uc "an OutOfMemoryError"
    :expect "rethrown: after a JVM error nothing can be trusted, so it should stop the program."
    :code ((wrap (fn [] (throw (OutOfMemoryError. "simulated")))))
    :check (fn [{:keys [thrown]}]
             (when-not (instance? OutOfMemoryError thrown)
               "a JVM error was turned into a bucket error.")))

(uc "an exception hidden in a lazy sequence"
    :expect "nothing is realized by default: the bucket succeeds, the log shows the sequence as unrealized, and the error is thrown later by whoever consumes it."
    :code (let [r (wrap (fn [xs] (map (fn [x] (/ 10 x)) xs)) [1 0 2])]
            {:failed? (b/failed? r)
             :logs (values r)
             :consuming-the-value (try (doall (:value r)) (catch Exception e (str "threw " (.getSimpleName (class e)))))})
    :check (fn [{:keys [thrown]}]
             (when thrown
               (str "`" (.getSimpleName (class thrown)) "` escapes `wrap` as a raw throw."))))

(uc "the same lazy sequence with :realize :all"
    :expect "the result is realized inside `wrap`, so the error lands in the bucket."
    :code (wrap {:return-limits {:realize :all}} (fn [xs] (map (fn [x] (/ 10 x)) xs)) [1 0 2])
    :check (fn [{:keys [value]}]
             (when-not (b/failed? value)
               "`:realize :all` didn't catch the error.")))

(uc "a lazy result that someone already started consuming"
    :expect "the log shows the part that exists, and nothing more is realized."
    :code (let [calls (atom 0)
                r (wrap (fn [] (let [xs (map (fn [x] (swap! calls inc) x) (range 100))]
                                 (first xs)
                                 xs)))
                r (r)]
            {:calls-before-logging 32 :calls-after @calls
             :returning (first (filter (fn [x] (str/starts-with? x "returning")) (values r)))}))

(uc "nil is not an error"
    :expect "`parse-long` returns nil for bad input, which is a successful bucket with a nil value."
    :code (wrap parse-long "abc"))

(uc "a pipeline of ordinary functions with a failure in the middle"
    :expect "each step is traced, the failure stops the rest, and the skipped steps are logged."
    :code (-> " 12x "
              ((wrap str/trim))
              ((wrap parse-long))
              ((wrap (fn [x] (* x 2))))
              ((wrap str))))

(uc "the same pipeline with a step that throws"
    :expect "the exception stops the rest."
    :code (-> " 12x "
              ((wrap str/trim))
              ((wrap Long/parseLong))
              ((wrap (fn [x] (* x 2))))))

(uc "retry a flaky function with recover"
    :expect "each attempt is traced, failures are recovered from, and the third attempt succeeds."
    :code (do (reset! attempts 0)
              (let [fetch (fn [] (wrap flaky-fetch 7))]
                (-> (fetch)
                    (b/recover (fn [_] (fetch)))
                    (b/recover (fn [_] (fetch)))))))

(uc "a fallback value"
    :expect "the failure is replaced by a default and processing continues."
    :code (-> (wrap Long/parseLong "n/a")
              (b/recover (fn [_] (b/grab 0)))
              ((wrap inc))))

;;; ---------------------------------------------------- 3. observability

(reset! section "3. Seeing what functions do")

(uc "a function that prints"
    :expect "the printed lines go into the logs at the call's indent, not to the console."
    :code (wrap chatty-total [10 20 12]))

(uc "a function that writes to stderr"
    :expect "unclear: stdout is captured, is *err*?"
    :code (let [err (java.io.StringWriter.)
                r (binding [*err* err]
                    ((wrap (fn [] (binding [*out* *err*] (println "careful!")) :done))))]
            {:logs (values r) :went-to-stderr (str/trim (str err))}))

(uc "a function that prints from another thread"
    :expect "output from futures and pmap is captured, because Clojure passes bindings to them; a raw Java thread isn't."
    :code (let [r (wrap (fn [xs]
                          (let [squares (doall (pmap (fn [x] (println "pmap squaring" x) (* x x)) xs))
                                t (Thread. (fn [] (println "raw thread says hi")))]
                            (.start t) (.join t)
                            @(future (println "future says hi"))
                            squares))
                        [1 2 3])]
            {:value (:value r) :logs (values r)}))

(uc "a large return value"
    :expect "the `returning:` line is cut to the default limits (25 items, 40 lines)."
    :code (let [r ((wrap (fn [] (vec (range 5000)))))
                line (first (filter (fn [x] (str/starts-with? x "returning")) (values r)))]
            {:returning-line-chars (count line) :lines (count (str/split-lines line))
             :last-lines (take-last 2 (str/split-lines line))})
    :check (fn [{:keys [value]}]
             (when (> (:returning-line-chars value 0) 10000)
               (str "a 5000-element vector makes a " (:returning-line-chars value)
                    "-character log entry. `args:` has the same issue. Consider *print-length*/*print-level* limits for logged values."))))

(uc "adjusting the limits"
    :expect "per line, per value, and globally."
    :code (let [data {:rows (vec (range 100)) :note (str/join (repeat 300 "x")) :deep [[[[[[[[1]]]]]]]]}
                args (fn [r] (first (filter (fn [x] (str/starts-with? x "args")) (values r))))]
            (array-map
             :defaults (args (wrap {:log-return? false} identity data))
             :per-line (args (wrap {:log-return? false :args-limits {:max-items 3 :max-string 10}} identity data))
             :per-value (args (wrap {:log-return? false} identity
                                    (assoc data :rows (bucket.log.limit/with-limits (vec (range 100)) {:max-items 5}))))
             :global (binding [bucket.log.limit/*limits* (assoc bucket.log.limit/default-limits :max-depth 2)]
                       (args (wrap {:log-return? false} identity data))))))

(uc "recursion through a wrapped function, keeping only the value"
    :expect "the inner calls' traces are lost, because the inner buckets are unwrapped with :value."
    :code (do (declare wfact)
              (def wfact (wrap (fn fact [n] (if (<= n 1) 1 (* n (:value (wfact (dec n))))))))
              (wfact 3)))

(uc "recursion through a wrapped function, returning buckets"
    :expect "the function returns a bucket built from the inner call, so the nested traces are kept and indented."
    :code (do (declare wfact2)
              (def wfact2 (wrap (fn fact [n]
                                  (if (<= n 1)
                                    1
                                    (b/stir-in (wfact2 (dec n)) (fn [x] (* n x)))))))
              (wfact2 3)))

;;; ------------------------------------------------- 4. composition

(reset! section "4. Composing with collections and other functions")

(uc "map a wrapped function over values with gather-with"
    :expect "each item is traced; the one bad item is an error tagged with its bucket, the rest succeed."
    :code (b/gather-with (wrap Long/parseLong) ["1" "2x" "3"]))

(uc "map a wrapped function over buckets"
    :expect "`mapv` over buckets works directly."
    :code (mapv :value (mapv (wrap inc) [(b/grab 1) (b/grab 2)])))

(uc "pass a wrapped function to pass"
    :expect "`pass` hands the step a value, which the wrapped function grabs, so it works as a step."
    :code (b/pass (b/grab 2) (wrap inc)))

(uc "three ways to put an ordinary function in a chain"
    :expect "all give 6; only the wrapped ones leave a trace."
    :code (let [b (b/grab 5)]
            (multi :stir-in (b/stir-in b inc)
                   :thread-wrapped (-> b
                                       ((wrap inc)))
                   :pass-wrapped (b/pass b (wrap inc)))))

(uc "comp, partial and anonymous functions"
    :expect "composition works; the trace names show which kinds of function have readable names."
    :code (mapv (fn [x] (first (values (wrap x " Hi "))))
                [(comp str/upper-case str/trim) (partial str "x") (fn [x] (str/trim x)) str/trim]))

(uc "a bucket threaded through many wrapped calls"
    :expect "starting from a plain 0, every call adds its trace to the same bucket; the log grows linearly."
    :code (let [r (reduce (fn [acc x] (wrap + acc x)) 0 (range 1 101))]
            {:value (:value r) :log-entries (count (:logs r)) :first-four (take 4 (values r))}))

;;; ------------------------------------------------------- 5. secrets

(reset! section "5. Secrets")

(uc "a marked password passed to a function that expects a string"
    :expect "the password is hidden in the logs and the check succeeds."
    :code (wrap check-password "ann" (secret/mark "hunter2"))
    :check (fn [{:keys [value]}]
             (when (false? (:value value))
               "an ordinary function receives the marked `Secret` object, not the string, so `(= pw \"hunter2\")` is silently false.")))

(uc "a revealed password that the function prints, passes on and throws with"
    :expect "the function works on the real value, but the password appears nowhere in the logs or errors."
    :code (multi
           :passed-on (wrap (fn [user pw]
                              (println "checking" user "with" pw)
                              (wrap check-password user pw))
                            "ann" (secret/mark "hunter2"))
           :thrown (wrap (fn [user pw]
                           (throw (ex-info (str "login failed for " user " using " pw) {:pw pw})))
                         "bob" (secret/mark "hunter2")))
    :check (fn [{:keys [value]}]
             (when (some (fn [x] (str/includes? (with-out-str (b/print x :out :stdout)) "hunter2")) (filter b/bucket? (vals value)))
               "the password leaks into the printed bucket.")))

(uc "a flagged key in a config map"
    :expect "the key is hidden in `args:` and `returning:`, and the function sees the real value."
    :code (wrap {:secret-keys #{:conn-str} :check-secrets? false}
                (fn [cfg] (assoc cfg :connected (str/starts-with? (:conn-str cfg) "postgres://")))
                {:host "db1" :conn-str "postgres://app:pw@db1/app"}))

;;; ------------------------------------------------ 6. existing code

(reset! section "6. Tracing existing code")

(uc "replace a var with its wrapped version"
    :expect "callers of the var break: `wrap` returns a bucket where the caller expects a value. `wrap` is for code built around buckets."
    :code (with-redefs [total (wrap total)]
            (report [1 2 3])))

(uc "funnel existing functions and trace a call"
    :expect "the functions keep their contract (`report` still returns a string); inside `fill`, every call to them is recorded, nested, in a bucket."
    :code (b/with-funnels [#'total #'report]
            (fn []
              (multi :untraced-call (report [1 2 3])
                     :filled (b/fill report [1 2 3]))))
    :check (fn [{:keys [value thrown]}]
             (when (or thrown (not= "total=6" (:untraced-call value)))
               "funneling changed what the function returns.")))

(uc "an exception inside funneled code, under fill"
    :expect "the code's own try/catch still works; the trace shows where the exception was thrown; an exception escaping the traced function becomes the bucket's error."
    :code (b/with-funnels [#'flaky-fetch #'total]
            (fn []
              (reset! attempts 0)
              (multi :caught-by-the-code (b/fill (fn [] (try (flaky-fetch 7) (catch Exception _ :fallback))))
                     :escaping (b/fill flaky-fetch 7)))))

;;; ------------------------------------------------ 7. infinite data

(reset! section "7. Infinite and lazy data (each in a fresh JVM, killed after 30 s)")

(uc "a function that returns an infinite sequence"
    :expect "the bucket holds the lazy sequence and you take what you need; the logs show only what exists."
    :timeout-ms 120000
    :code (in-fresh-jvm 30 "(println (take 3 (:value ((wrap range)))))")
    :check (fn [{:keys [value]}]
             (when (str/starts-with? (str (:result value)) "still running")
               "never returns: the `returning:` log tries to print the whole infinite sequence.")))

(uc "an infinite sequence as an argument"
    :expect "the function gets the lazy sequence; `args:` shows only what exists."
    :timeout-ms 120000
    :code (in-fresh-jvm 30 "(println (:value (wrap (fn [xs] (take 3 xs)) (range))))")
    :check (fn [{:keys [value]}]
             (when (str/starts-with? (str (:result value)) "still running")
               "never returns: the `args:` log tries to print the whole infinite sequence.")))

(uc "an infinite sequence with logging of values off"
    :expect "works, since nothing prints the sequence."
    :timeout-ms 120000
    :code (in-fresh-jvm 30 "(println (:value (wrap {:log-args? false :log-return? false} (fn [xs] (take 3 xs)) (range))))"))

(uc "printing a bucket that holds an infinite sequence"
    :expect "the printout shows what exists, without realizing more."
    :timeout-ms 120000
    :code (in-fresh-jvm 30 "(bucket.spouts.print/->stdout (b/grab (range)))")
    :check (fn [{:keys [value]}]
             (when (str/starts-with? (str (:result value)) "still running")
               "`bucket.spouts.print` (used by `spill :bucket-out`) never finishes on an infinite value.")))

;;; ------------------------------------------------------ 8. cost

(reset! section "8. Overhead")

(uc "time per call"
    :expect "microseconds per call; wrap costs more than bucketize because of tracing, printing and stdout capture."
    :timeout-ms 120000
    :code (let [b1 (b/grab 1) b2 (b/grab 2)
                bz (b/bucketize +)
                wz (wrap +)
                quiet (wrap {:log-args? false :log-return? false :log-function? false :redirect-stdout? false} +)]
            (array-map :plain-us (us-per-call 20000 (fn [] (+ 1 2)))
                       :bucketize-us (us-per-call 20000 (fn [] (bz b1 b2)))
                       :wrap-quiet-us (us-per-call 20000 (fn [] (quiet b1 b2)))
                       :wrap-us (us-per-call 20000 (fn [] (wz b1 b2))))))

;;; ------------------------------------------------------------------- run

(let [results (mapv run-case @cases)
      n (write-report results "examples/wrapping.md"
                      :title "Wrapping ordinary functions"
                      :intro (str "Generated by `clojure -M examples/wrapping.clj`. What `grab`, `bucketize` and "
                                  "`wrap` do for functions that know nothing about buckets: clojure.core, Java "
                                  "methods, legacy code.\n\n"))]
  (println (count results) "cases," n "flagged -> examples/wrapping.md")
  (shutdown-agents)
  (System/exit 0))
