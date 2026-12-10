;; Run from the repo root:  clojure -M examples/usecases.clj
;;
;; Builds buckets, transforms, combines, wraps, pours and spills them, and writes
;; what actually happened to examples/usecases.md. Each case states what a person
;; would expect; a `:check` returning a string flags behaviour that looks wrong.

(ns usecases
  (:require [bucket :as b]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.spouts :as spouts]
            [bucket.spouts.reserve :as reserve]
            [bucket.wrap :refer [wrap]]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.pprint :as pp]
            [clojure.string :as str]))

;;; ---------------------------------------------------------------- harness

(load-file "examples/harness.clj")
(refer 'harness)

;;; --------------------------------------------------------------- fixtures

(defn add [x y] (+ x y))
(defn mul [x y] (* x y))
(defn fetch-user [id] {:id id :name (str "user-" id) :tier (if (even? id) :pro :free)})
(defn price [user qty] (* qty (if (= :pro (:tier user)) 8 10)))
(defn noisy-total [prices]
  (println "summing" (count prices) "prices")
  (reduce + prices))
(defn charge [user amount]
  (if (> amount 25)
    (throw (ex-info "card declined" {:user (:id user) :amount amount}))
    {:charged amount :user (:id user)}))

(defn tmp-dir []
  (str (java.nio.file.Files/createTempDirectory "bucket-usecases" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn files-under [dir]
  (->> (file-seq (io/file dir)) (filter (fn [x] (.isFile x))) (map (fn [x] (.getPath x))) sort vec))

(defn rel [root path] (str/replace path (str root "/") ""))

(defn strip-ts
  "Replace the 15-digit filename timestamp so the report is stable."
  [s]
  (str/replace s #"\d{15}" "<ts>"))

(defn- spill-to-tmp
  "Report harness only, not part of the library: call `spouts/spill` with its
   :out-dir pointed at a fresh temp dir, so the files spill writes don't land in
   the repo, and return the value plus the files written. The case's stdout is
   captured by `run-case`."
  [bk & opts]
  (let [dir (tmp-dir)
        value (apply spouts/spill bk :out-dir dir opts)]
    {:value value
     :files (mapv (comp strip-ts (fn [x] (rel dir x))) (files-under dir))}))

;;; ------------------------------------------------------------ 1. creating

(reset! section "1. Creating buckets")

(uc "grab a plain value"
    :expect "a bucket with the value, no error, empty meta and logs, and a generated id and name."
    :code (b/grab 42))

(uc "grab with name, meta and a starting log"
    :expect "everything I passed is kept."
    :code (b/grab {:order 7} :name "order-7" :meta {:user "ann"} :logs (log/log [] "order received")))

(uc "grab with a typo in an option key"
    :expect "a complaint about `:nmae`, or at least the typo shouldn't be silently dropped."
    :code (b/grab "data" :nmae "my-bucket")
    :check (fn [{:keys [thrown]}]
             (when-not thrown
               "unknown keyword options are silently ignored.")))

(uc "grab a keyword value followed by options"
    :expect "the value is `:pending` and the meta is set."
    :code (b/grab :pending :meta {:queue "jobs"}))

(uc "grab an exception error"
    :expect "a failed bucket carrying the exception."
    :code (b/grab nil :errors [(ex-info "db down" {:host "db1"}) "could not connect"]))

(uc "grab without a name"
    :expect "no invented name: the `:name` key is absent."
    :code (b/grab 1)
    :check (fn [{:keys [value]}]
             (when (contains? value :name) "an unnamed bucket still gets a `:name` key.")))

(uc "grab a message-only error"
    :expect "a failed bucket, so later steps are skipped."
    :code (b/pass (b/grab nil :errors ["validation failed: qty must be > 0"])
                  (fn [_] (b/grab :should-not-run)))
    :check (fn [{:keys [value]}]
             (when (= :should-not-run (:value value))
               "an error with only a message is not treated as an error: `pass` ran the next step.")))

;;; ---------------------------------------------------------- 2. transforming

(reset! section "2. Transforming a bucket")

(uc "stir-in pure functions"
    :expect "the value goes through each function, and logs are untouched."
    :code (->> (b/grab "  Hello ") (b/stir-in str/trim) (b/stir-in str/upper-case)))

(uc "stir-in a function that throws"
    :expect "the exception becomes the bucket's error, so the chain can carry on short-circuiting."
    :code (->> (b/grab "abc") (b/stir-in parse-long) (b/stir-in inc))
    :check (fn [{:keys [thrown]}]
             (when thrown
               "an exception inside `stir-in` escapes as a raw throw instead of becoming one of the bucket's errors.")))

(uc "pass steps that return buckets with logs"
    :expect "the value is threaded through and the logs accumulate in order."
    :code (-> (b/grab 3 :logs (log/log [] "start"))
              (b/pass (fn [id] (b/grab (fetch-user id) :logs (log/log [] "fetched user"))))
              (b/pass (fn [u] (b/grab (price u 2) :logs (log/log [] (str "priced for " (:tier u))))))))

(uc "pass a step that forgets to grab"
    :expect "a clear error message saying the step must return a bucket."
    :code (b/pass (b/grab 5) (fn [x] (* x 2)))
    :check (fn [{:keys [thrown value]}]
             (cond
               thrown (str "a step returning a plain value throws a cryptic `" (.getSimpleName (class thrown)) "`.")
               (not (b/failed? value)) "the mistake isn't reported as an error.")))

(uc "pass a step whose bucket carries meta"
    :expect "the step's meta is merged in, like `wrap` does."
    :code (b/pass (b/grab 1 :meta {:request-id "r-1"})
                  (fn [x] (b/grab (inc x) :meta {:cache :hit})))
    :check (fn [{:keys [value]}]
             (when-not (contains? (:meta value) :cache)
               "`pass` (`bind`) discards the meta of the bucket the step returns; only the outer meta survives. `wrap` merges both, so the two are inconsistent.")))

(uc "pass with a meta strategy"
    :expect "`:take-first` keeps the incoming meta, `[:take-if pred]` picks the first meta that matches."
    :code (let [b (b/grab 1 :meta {:request-id "r-1"})
                step (fn [x] (b/grab (inc x) :meta {:cache :hit}))]
            (multi :merge (:meta (b/pass b step))
                   :take-first (:meta (b/pass b step :meta :take-first))
                   :take-last (:meta (b/pass b step :meta :take-last))
                   :take-if (:meta (b/pass b step :meta [:take-if :cache])))))

(uc "pass with :on-failure strategies"
    :expect "`:skip` leaves the value alone, `:continue` runs anyway and keeps the warning, `[:continue-if pred]` decides per error."
    :code (let [warned (b/grab 5 :errors [{:message "stale cache" :recoverable? true}])
                broken (b/grab nil :errors [{:message "db down"}])
                double (fn [x] (b/grab (* 2 (or x 0)) :logs (log/log [] "doubled")))
                ok? [:continue-if (fn [x] (every? :recoverable? x))]]
            (multi :skip (b/pass warned double)
                   :continue (b/pass warned double :on-failure :continue)
                   :continue-if-recoverable (b/pass warned double :on-failure ok?)
                   :continue-if-not-recoverable (b/pass broken double :on-failure ok?))))

(uc "recover from a failure"
    :expect "the failure is replaced by the handler's bucket, the logs show the skipped step and what was recovered from, and later steps run again."
    :code (-> (b/grab 7 :name "order-7")
              (b/pass (fn [_] (b/grab nil :errors [(ex-info "db down" {:host "db1"})])))
              (b/pass (fn [x] (b/grab (str "loaded " x))))
              (b/recover (fn [errors] (b/grab {:source :cache :errors-seen (count errors)})))
              (b/pass (fn [x] (b/grab (assoc x :ok true) :logs (log/log [] "continued"))))))

(uc "pass short-circuits on error"
    :expect "the step isn't run and the error and logs are kept."
    :code (b/pass (b/grab nil :errors [(ex-info "nope" {})] :logs (log/log [] "before failure"))
                  (fn [_] (b/grab :unreachable))))

(uc "pass-> composes steps"
    :expect "the same result as two passes."
    :code (let [step (b/pass-> (fn [id] (b/grab (fetch-user id)))
                               (fn [u] (b/grab (price u 3))))]
            (step 4)))

(uc "bucketize a unary function"
    :expect "the function now takes and returns a bucket."
    :code ((b/bucketize str/upper-case) (b/grab "abc")))

(uc "bucketize a two-argument function"
    :expect "this to work, or to point me at `wrap`."
    :code ((b/bucketize add) (b/grab 1) (b/grab 2))
    :check (fn [{:keys [thrown]}]
             (when thrown
               "`bucketize` only handles one-argument functions.")))

(uc "consolidate a nested bucket"
    :expect "the inner value, with both levels' logs."
    :code (b/consolidate (b/grab (b/grab 5 :logs (log/log [] "inner")) :logs (log/log [] "outer"))))

(uc "consolidate a bucket whose value is a plain map"
    :expect "an error, because the value isn't a bucket."
    :code (b/consolidate (b/grab {:a 1}))
    :check (fn [{:keys [value]}]
             (when-not (and (bucket-like? value) (b/failed? value))
               "`consolidate` turns a plain map value into a malformed bucket instead of failing.")))

;;; ------------------------------------------------------------- 3. gathering

(reset! section "3. Gathering several buckets")

(uc "gather independent buckets"
    :expect "a vector of the values, all logs in order, and probably the meta merged."
    :code (b/gather [(b/grab 1 :meta {:a 1} :logs (log/log [] "one"))
                     (b/grab 2 :meta {:b 2} :logs (log/log [] "two"))])
    :check (fn [{:keys [value]}]
             (when (empty? (:meta value))
               "`gather` drops every input's meta.")))

(uc "gather with failed buckets"
    :expect "all errors are collected, each recording which bucket it came from, along with all logs."
    :code (b/gather [(b/grab 1 :logs (log/log [] "one"))
                     (b/grab nil :errors [(ex-info "two failed" {})] :logs (log/log [] "two"))
                     (b/grab nil :errors ["three failed"] :logs (log/log [] "three"))]))

(uc "gather with strategies"
    :expect "each option changes only its part of the result."
    :code (let [bs [(b/grab 1 :meta {:a 1} :logs (log/log [] "one"))
                    (b/grab nil :meta {:b 2} :errors ["two failed"] :logs (log/log [] "two"))
                    (b/grab nil :meta {:c 3} :errors ["three failed"] :logs (log/log [] "three"))]]
            (multi :defaults (b/gather bs)
                   :take-first-everything (b/gather bs :logs :take-first :meta :take-first :errors :take-first)
                   :no-logs-meta-count (b/gather bs :logs :none :meta (fn [metas] {:inputs (count metas)})))))

(uc "gather-with over ids"
    :expect "each id is fetched and the results are collected."
    :code (b/gather-with (fn [id] (b/grab (fetch-user id) :logs (log/log [] (str "fetched " id)))) [1 2]))

(uc "gather buckets that share history"
    :expect "the shared \"start\" log appears once."
    :code (let [base (b/grab 10 :logs (log/log [] "start"))
                plus (b/stir-in inc base)
                times (b/stir-in (fn [x] (* 2 x)) base)]
            (b/gather [plus times]))
    :check (fn [{:keys [value]}]
             (when (> (count (filter (fn [x] (= "start" (:value x))) (:logs value))) 1)
               "`gather` duplicates a shared ancestor's logs.")))

;;; ------------------------------------------------------------------ 4. wrap

(reset! section "4. Calling functions with wrap")

(uc "wrap a two-argument function"
    :expect "the function is called with the values, with trace and argument logs."
    :code (wrap add (b/grab 2) (b/grab 3)))

(uc "wrap a pipeline with printing and an exception"
    :expect "the printed output appears in the logs, and the decline becomes the error with the trace kept."
    :code (let [user (wrap fetch-user (b/grab 1 :name "checkout" :meta {:session "s-9"}))
                prices (wrap (fn [u] [(price u 1) (price u 2)]) user)
                total (wrap noisy-total prices)]
            (wrap charge user total)))

(uc "wrap nested calls"
    :expect "the inner traces are indented under the outer ones."
    :code (letfn [(line-total [u qty] (b/pass (wrap price (b/grab u) (b/grab qty))
                                              (fn [p] (b/grab {:qty qty :total p}))))
                  (checkout [id]
                    (b/pass (wrap fetch-user (b/grab id))
                            (fn [u] (wrap line-total (b/grab u) (b/grab 2)))))]
            (wrap checkout (b/grab 2))))

(uc "wrap with a flagged secret key"
    :expect "the connection string is redacted, and the host stays visible."
    :code (wrap {:secret-keys #{:conn-str}}
                (fn [cfg] (:host cfg))
                (b/grab {:host "db1" :conn-str "postgres://app:pw@db1/x"})))

(uc "wrap logs a large return value"
    :expect "the returned map is pretty-printed over several lines, aligned under `returning:`, in the printed log."
    :code (spill-to-tmp (wrap (fn [id] {:id id :name "Ann Example" :email "ann@example.com"
                                        :roles [:admin :billing :support] :tier :pro
                                        :address {:street "1 Main St" :city "Springfield"}})
                              (b/grab 7))
                        :log-out :stdout :meta-out :none :error-out :none))

(uc "wrap a secret marked with secret/mark"
    :expect "the password is hidden in the logs, and the function receives the real string."
    :code (wrap (fn [user pw] (count pw)) (b/grab "ann") (b/grab (secret/mark "correct horse battery staple")))
    :check (fn [{:keys [value]}]
             (when (some (fn [x] (str/includes? (str (:value x)) "correct horse")) (:logs value))
               "a marked secret still shows up in the logs.")))

(uc "wrap a secret passed as a plain argument without marking it"
    :expect "shown for contrast: an unmarked secret that the regex doesn't recognise is logged as is. Mark it (case above) or flag its key."
    :code (wrap (fn [user pw] (count pw)) (b/grab "ann") (b/grab "correct horse battery staple")))

(reset! section "5. Pouring buckets into each other")

(uc "pour-into with defaults"
    :expect "`:auto` gathers two plain values into `[from to]`; the logs are from's then to's, the poured-in ones tagged with their origin."
    :code (spouts/pour-into (b/grab 2 :logs (log/log [] "new")) (b/grab 1 :logs (log/log [] "old")))
    :check (fn [{:keys [thrown value]}]
             (cond
               thrown (str "the default `:pour-type` throws `" (.getSimpleName (class thrown)) "`.")
               (not= [1 2] (:value value)) "the default `:pour-type` doesn't combine plain values sensibly.")))

(uc "pour-into :auto by type"
    :expect "a function is applied, maps merge (to wins), sequences concatenate, sets union, nil gives the other value."
    :code (let [pour (fn [x y] (:value (spouts/pour-into (b/grab x) (b/grab y))))]
            {:function (pour 41 inc)
             :maps (pour {:b 2 :c 3} {:a 1 :b 0})
             :sequences (pour [3 4] [1 2])
             :sets (pour #{2 3} #{1 2})
             :nil-from (pour 5 nil)
             :mismatched (pour [2] {:a 1})}))

(uc "pour-into :gather"
    :expect "`[from-value to-value]`, logs from both, and meta merged."
    :code (spouts/pour-into (b/grab 2 :meta {:b 2} :logs (log/log [] "to"))
                            (b/grab 1 :meta {:a 1} :logs (log/log [] "from"))
                            :pour-type :gather))

(uc "pour-into :drop"
    :expect "the to-bucket's value only."
    :code (spouts/pour-into (b/grab :new) (b/grab :old) :pour-type :drop))

(uc "pour-into :stir-in with a function"
    :expect "the from-bucket's function is applied to the to-bucket's value."
    :code (spouts/pour-into (b/grab 41) (b/grab inc) :pour-type :stir-in))

(uc "pour-into with README pour types"
    :expect "a clear error naming the valid pour types (the README used to document `:drop-old`)."
    :code (spouts/pour-into (b/grab :new) (b/grab :old) :pour-type :drop-old)
    :check (fn [{:keys [thrown]}]
             (when (or (nil? thrown) (str/includes? (str (ex-message thrown)) "No matching clause"))
               "an unknown pour type isn't reported clearly.")))

(uc "pour a failed bucket into a good one"
    :expect "the result is failed. An error shouldn't vanish."
    :code (spouts/pour-into (b/grab 2) (b/grab nil :errors [(ex-info "upstream failed" {})]) :pour-type :gather)
    :check (fn [{:keys [value]}]
             (when (and (bucket-like? value) (not (b/failed? value)))
               "`pour-into` silently drops the from-bucket's errors.")))

(uc "pour a good bucket into a failed one"
    :expect "the result is failed."
    :code (spouts/pour-into (b/grab nil :errors [(ex-info "this step failed" {})]) (b/grab 1) :pour-type :gather))

(uc "pour a bucket into one derived from it"
    :expect "`:concat` keeps every event, but the history the two share is the same entries, so \"loaded\" appears once."
    :code (let [loaded (b/grab [3 1 2] :logs (log/log [] "loaded"))
                sorted (b/pass loaded (fn [xs] (b/grab (sort xs) :logs (log/log [] "sorted"))))]
            (spouts/pour-into sorted loaded :pour-type :drop))
    :check (fn [{:keys [value]}]
             (when (> (count (filter (fn [x] (= "loaded" (:value x))) (:logs value))) 1)
               "the history the two buckets share is duplicated.")))

(uc "pour-into log strategies"
    :expect "each strategy picks a different part of the combined logs."
    :code (let [to (b/grab 2 :logs (log/log [] "to: start"))
                from (b/grab 1 :logs (-> [] (log/log "from: ok") (log/log "from: retry" :level :warning)))
                logs (fn [& more] (mapv :value (:logs (apply spouts/pour-into to from :pour-type :drop more))))]
            {:concat (logs)
             :take-first (logs :logs :take-first)
             :take-last (logs :logs :take-last)
             :drop (logs :logs :drop)
             :keep-if-warning (logs :logs [:keep-if (fn [x] (= :warning (:level x)))])
             :keep-if-poured-in (logs :logs [:keep-if :bucket])}))

(uc "pour-into with :logs :chronological"
    :expect "the logs are interleaved by time, and indentation still reads sensibly."
    :code (let [a (b/grab 1 :logs (log/log [] "a: first"))
                _ (Thread/sleep 2)
                c (b/grab 2 :logs (log/log [] "c: second"))
                _ (Thread/sleep 2)
                a2 (b/pass a (fn [x] (b/grab x :logs (log/log [] "a: third" :indent 4))))]
            (spouts/pour-into c a2 :pour-type :gather :logs :chronological)))

(uc "pour-into :snapshot meta"
    :expect "the from-bucket's meta is recorded under `:previous-buckets`."
    :code (spouts/pour-into (b/grab 2 :meta {:step 2}) (b/grab 1 :meta {:step 1}) :pour-type :drop :meta-merge-type :snapshot))

;;; ---------------------------------------------------------------- 6. spouts

(reset! section "6. Getting things out")

(uc "drain the parts"
    :expect "each accessor returns its field."
    :code (let [bk (b/grab 5 :name "n" :meta {:k 1})]
            {:value (spouts/drain-value bk)
             :name (spouts/drain-name bk)
             :meta (spouts/drain-meta bk)
             :errors (spouts/drain-errors bk)
             :ts-is-recent (< (- (System/currentTimeMillis) (spouts/drain-timestamp bk)) 60000)}))

(uc "spill to stdout only"
    :expect "the logs and meta are printed and the value is returned, with no files."
    :code (spill-to-tmp (wrap add (b/grab 1) (b/grab 2))
                        :log-out :stdout :meta-out :stdout :error-out :stdout :bucket-out :none))

(uc "spill with default options"
    :expect "per the docstring, logs, meta and errors to stdout and files, and the full bucket only if asked (`:bucket-out` defaults to `:none`)."
    :code (spill-to-tmp (b/grab 1 :name "job-1" :logs (log/log [] "done")))
    :check (fn [{:keys [value out]}]
             (let [problems (cond-> []
                              (some (fn [x] (str/includes? x "-bucket-bucket")) (:files value))
                              (conj "the full-bucket dump is named `…-bucket-bucket.edn` because `bucket.spouts.print/->file` appends `-bucket` to a name that already ends in `-bucket`.")
                              (some (fn [x] (str/includes? x "bucket")) (:files value))
                              (conj "the full bucket is dumped even though `:bucket-out` should default to `:none`.")
                              (str/includes? out "=== Bucket ===")
                              (conj "The whole bucket is also pretty-printed to stdout by default."))]
               (when (seq problems) (str/join " " problems)))))

(uc "spill a bucket that has the default name"
    :expect "readable file names."
    :code (spill-to-tmp (b/grab 1) :log-out :file :meta-out :none :bucket-out :file)
    :check (fn [{:keys [value]}]
             (when (some (fn [x] (str/includes? x "-bucket-bucket")) (:files value))
               "the full-bucket dump of a default-named bucket is called `<ts>-<id>-bucket-bucket.edn`, because `bucket.spouts.print/->file` appends `-bucket` to a name that already ends in `-bucket`.")))

(uc "spill a failed bucket and continue"
    :expect "both errors are printed (the exception with its stack trace, the message as a message) and nil is returned, without exiting the JVM."
    :code (spill-to-tmp (b/grab nil :errors [(ex-info "boom" {}) "boom happened"])
                        :log-out :none :meta-out :none :bucket-out :none :error-out :stdout)
    :check (fn [{:keys [out]}]
             (when (str/includes? out "stacktrace:\nboom happened")
               "a message is printed as a stacktrace.")))

(uc "error/handle with its default options (run in a separate JVM)"
    :expect "the error is printed. Ending the process should be something I opt into."
    :code (let [script (str "(require 'bucket 'bucket.error)"
                            "(bucket.error/handle (bucket/grab nil :errors [(Exception. \"x\")]) :out :none)"
                            "(println \"still alive\")")
                {:keys [exit out]} (sh/sh "clojure" "-M" "-e" script)]
            {:exit-code exit :stdout (str/trim out)})
    :check (fn [{:keys [value]}]
             (when (not= 0 (:exit-code value))
               "`bucket.error/handle` ends the process by default.")))

(uc "spill with :require-value on a nil value"
    :expect "a clear exception that names `spill`."
    :code (spouts/spill (b/grab nil) :log-out :none :meta-out :none :error-out :none :require-value true)
    :check (fn [{:keys [out thrown]}]
             (when (or (str/includes? (str out (some-> thrown ex-message)) "spill-formatted")
                       (not (str/starts-with? (str (some-> thrown ex-message)) "spill:")))
               "the message doesn't point the user at `spill`.")))

(uc "serialize to EDN and read it back"
    :expect "a round-trip that keeps the value and logs."
    :code (let [s (reserve/serialize-bucket (b/grab {:qty 2} :logs (log/log [] "x")) :out :none)]
            (select-keys (read-string s) [:value :logs])))

(uc "serialize a failed bucket to EDN"
    :expect "a string I can save and read back."
    :code (let [s (reserve/serialize-bucket (b/grab nil :errors [(ex-info "boom" {}) "trace"]) :out :none)]
            (read-string s))
    :check (fn [{:keys [thrown]}]
             (when thrown
               "an EDN dump of a failed bucket can't be read back.")))

(uc "serialize a failed bucket to JSON"
    :expect "valid JSON with the error message."
    :code (reserve/serialize-bucket (b/grab #{:a} :errors [(ex-info "boom" {}) "trace"]) :format :json :out :none))

(uc "summarize and collect-metrics"
    :expect "a compact overview."
    :code (let [bk (wrap add (b/grab 1) (b/grab 2))]
            (multi :summarize (reserve/summarize bk)
                   :collect-metrics (update (reserve/collect-metrics bk) :time-span some?))))

(uc "collect-errors over mixed buckets"
    :expect "every error entry, each recording which bucket it came from."
    :code (reserve/collect-errors [(b/grab 1)
                                   (b/grab nil :errors [(ex-info "a" {})])
                                   (b/grab nil :errors ["only a message"])]))

(uc "secrets in printed output"
    :expect "flagged keys and marked values are hidden when spilling the bucket."
    :code (binding [secret/*secret-keys* #{:conn-str}]
            (spill-to-tmp (b/grab {:host "db1" :conn-str "postgres://app:pw@db1/x" :token (secret/mark "t0k")}
                                  :meta {:conn-str "also secret"})
                          :log-out :none :meta-out :stdout :error-out :none :bucket-out :stdout))
    :check (fn [{:keys [out]}]
             (when (re-find #"postgres|t0k|also secret" out)
               "a flagged key or marked value was printed.")))

(uc "filter logs to warnings and above"
    :expect "only the warning and the error remain."
    :code (-> (b/grab 1 :logs (-> [] (log/debug "d") (log/info "i") (log/warning "w") (log/error "e")))
              (log/filter :type :gte :value :warning)
              :logs
              (->> (map :value))))

;;; ------------------------------------------------------------------- run

(let [results (mapv run-case @cases)
      n (write-report results "examples/usecases.md"
                      :intro "Generated by `clojure -M examples/usecases.clj`.\n\n")]
  (println (count results) "use cases," n "flagged -> examples/usecases.md")
  (shutdown-agents)
  (System/exit 0))
