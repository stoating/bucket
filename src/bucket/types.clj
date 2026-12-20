(ns bucket.types
  "bucket's types, as malli schemas written as plain data: a vector or a
   keyword is a schema, so reading them needs no library. Every function
   of bucket carries its type as {:malli/schema [:=> [:cat args...] ret]};
   bucket's tests check every call against it.

   Each type's docstring ends with Type: and its schema, then every type
   that uses, all the way down: hovering over a type's name shows the
   whole type. bb types:sync writes that part from the schemas; write
   only the text above it.

   Use them in your own schemas: [:=> [:cat :int] types/Bucket] is a step
   taking an int, (types/bucket-of :int) a bucket holding one.")

(defn throwable?
  "Is `x` an exception or error (a java.lang.Throwable)?"
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (instance? java.lang.Throwable x))

(defn namespace?
  "Is `x` a namespace object, as (the-ns 'my.app) returns?"
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (instance? clojure.lang.Namespace x))

(defn not-blank?
  "Does string `s` hold anything but whitespace?"
  {:malli/schema [:=> [:cat :string] :boolean]}
  [s]
  (boolean (some (fn [c] (not (Character/isWhitespace (char c)))) s)))

(def Id
  "A bucket's id: a ULID string, such as \"01JFQ3X5K2...\". grab makes a
   new one; pass, stir-in and the other operations keep the first bucket's.
   Log and error entries carry it under :bucket once they move into another
   bucket.

   Type:
   ```clojure
   :string
   ```"
  :string)

(def Meta
  "A bucket's metadata: any map, {} when none was given. When buckets
   combine, a MetaFn says how their maps merge.

   Type:
   ```clojure
   :map
   ```"
  :map)

(def Level
  "The level of a log entry, from least to most severe. bucket.log/info,
   warning, ... make entries of each; skipped steps are :warning.

   Type:
   ```clojure
   [:enum :debug :info :warning :error :critical]
   ```"
  [:enum :debug :info :warning :error :critical])

(def Time
  "When a log entry was made: epoch milliseconds, as bucket makes it, or a
   java.time.Instant (export, serialize and the log filters read both).

   Type:
   ```clojure
   [:or int? inst?]
   ```"
  [:or int? inst?])

(def CallMarker
  "The :call of a traced call's --> and <-- entries, which
   bucket.export.span rebuilds the call tree from.
   - :event  :enter on the --> entry, :exit on the <-- entry
   - :fn     the function's name
   - :error  on :exit only, why the call failed

   Type:
   ```clojure
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]
   ```"
  [:map
   [:event [:enum :enter :exit]]
   [:fn :string]
   [:error {:optional true} :string]])

(def LogEntry
  "One log entry: your message, or the data of a call that wrap or fill
   recorded.
   - :depth   nesting level; a traced call's body is one deeper than its -->
   - :time    when it was made (Time)
   - :level   Level
   - :value   the message, or for a recorded entry its data (the args, a
              printed line, the returned value)
   - :kind    on recorded entries: :enter (-->), :args, :output (a printed
              line), :return, :exit (<--), or :skip (a skipped step)
   - :fn      on recorded entries: the function's name
   - :call    on --> and <-- entries (CallMarker)
   - :bucket  the Id of the bucket it came from, once it moved into another
   Recorded entries carry a few more keys (:caller, :passed?, ...); a log
   function adds its own (:indent, :note).

   Type:
   ```clojure
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:map
   [:depth nat-int?]
   [:time Time]
   [:level Level]
   [:value :any]
   [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
   [:fn {:optional true} :string]
   [:call {:optional true} CallMarker]
   [:bucket {:optional true} Id]])

(def Logs
  "A bucket's log entries, oldest first.

   Type:
   ```clojure
   [:vector LogEntry]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:vector LogEntry])

(def Thrown
  "An exception or error: any java.lang.Throwable.

   Type:
   ```clojure
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:fn {:error/message "should be a Throwable"} throwable?])

(def ErrorKind
  "Where an error entry came from:
   - :reported  your code reported it: a message, a map, data, an exception
   - :thrown    an exception thrown inside a step, caught by bucket
   - :invalid   a value that failed bucket/check, or an exception marked
                :bucket.error/invalid true
   - :misuse    bucket was called wrongly, say a step returned a plain value

   Type:
   ```clojure
   [:enum :reported :thrown :invalid :misuse]
   ```"
  [:enum :reported :thrown :invalid :misuse])

(def ErrorEntry
  "One error entry; a bucket holding any has failed.
   - :kind       ErrorKind
   - :message    what went wrong (an exception's message, or yours)
   - :exception  the exception, for :thrown entries and reported exceptions
   - :data       any data you reported, or what :explain said for :invalid
   - :bucket     the Id of the bucket it came from, once it moved into another

   Type:
   ```clojure
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; Id
   :string
   ```"
  [:map
   [:kind ErrorKind]
   [:message {:optional true} [:maybe :string]]
   [:exception {:optional true} Thrown]
   [:data {:optional true} :any]
   [:bucket {:optional true} Id]])

(def Errors
  "A bucket's error entries; non-empty means the bucket has failed.

   Type:
   ```clojure
   [:vector ErrorEntry]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; Id
   :string
   ```"
  [:vector ErrorEntry])

(def ErrorValue
  "What can be given as an error (to fail, or grab's :errors): an
   exception, a message string, a map, nil, or any other data. Each becomes
   an ErrorEntry: an exception or a string as :reported with its :message,
   a map as it is (:kind :reported when it has none), other data as :data.

   Type:
   ```clojure
   :any
   ```"
  :any)

(def Bucket
  "A value with its logs, errors and metadata: what every bucket operation
   takes and returns.
   - :id      Id, kept as the bucket moves through pass, stir-in, ...
   - :name    only when one was given
   - :meta    Meta, {} by default
   - :value   anything; nil once the bucket has failed
   - :logs    Logs, oldest first
   - :errors  Errors; the bucket has failed when this is non-empty
   (bucket-of :int) is a Bucket whose value is an int.

   Type:
   ```clojure
   [:map
    [:id Id]
    [:name {:optional true} :string]
    [:meta Meta]
    [:value :any]
    [:logs Logs]
    [:errors Errors]]

   ;; Id
   :string

   ;; Meta
   :map

   ;; Logs
   [:vector LogEntry]

   ;; Errors
   [:vector ErrorEntry]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:map
   [:id Id]
   [:name {:optional true} :string]
   [:meta Meta]
   [:value :any]
   [:logs Logs]
   [:errors Errors]])

(defn bucket-of
  "Bucket, its :value of type `value`, or nil once it has failed.

   ```clojure
   (bucket-of :int)
   ;; => [:map [:id Id] [:name {:optional true} :string] [:meta Meta]
   ;;     [:value [:maybe :int]] [:logs Logs] [:errors Errors]]
   ```"
  {:malli/schema [:=> [:cat :any] [:vector :any]]}
  [value]
  (mapv (fn [child] (if (and (vector? child) (= :value (first child))) [:value [:maybe value]] child))
        Bucket))

(def Predicate
  "A function of one value whose result is read as true or false.

   Type:
   ```clojure
   [:=> [:cat :any] :any]
   ```"
  [:=> [:cat :any] :any])

(def AnyFn
  "Any function, of any arguments, returning anything. Vars and keywords
   count: what can be called.

   Type:
   ```clojure
   [:=> [:cat [:* :any]] :any]
   ```"
  [:=> [:cat [:* :any]] :any])

(def Step
  "A function from a value to a Bucket: what pass, brigade and gather-with
   call, and what a brigade is. (step f) makes one from a plain function.

   Type:
   ```clojure
   [:=> [:cat :any] Bucket]

   ;; Bucket
   [:map
    [:id Id]
    [:name {:optional true} :string]
    [:meta Meta]
    [:value :any]
    [:logs Logs]
    [:errors Errors]]

   ;; Id
   :string

   ;; Meta
   :map

   ;; Logs
   [:vector LogEntry]

   ;; Errors
   [:vector ErrorEntry]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:=> [:cat :any] Bucket])

(def BucketFn
  "A function of any arguments returning a Bucket: what step, trace and
   bucketize make.

   Type:
   ```clojure
   [:=> [:cat [:* :any]] Bucket]

   ;; Bucket
   [:map
    [:id Id]
    [:name {:optional true} :string]
    [:meta Meta]
    [:value :any]
    [:logs Logs]
    [:errors Errors]]

   ;; Id
   :string

   ;; Meta
   :map

   ;; Logs
   [:vector LogEntry]

   ;; Errors
   [:vector ErrorEntry]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:=> [:cat [:* :any]] Bucket])

(def Thunk
  "A function of no arguments, called for what it returns or does.

   Type:
   ```clojure
   [:=> [:cat] :any]
   ```"
  [:=> [:cat] :any])

(def PureFn
  "A function from a value to a value: what stir-in calls on a bucket's
   value. It may throw: the exception becomes the bucket's error.

   Type:
   ```clojure
   [:=> [:cat :any] :any]
   ```"
  [:=> [:cat :any] :any])

(def ErrorHandler
  "What recover calls with a failed bucket's errors: it returns the Bucket
   that replaces the failure (a successful one clears the errors).

   Type:
   ```clojure
   [:=> [:cat Errors] Bucket]

   ;; Errors
   [:vector ErrorEntry]

   ;; Bucket
   [:map
    [:id Id]
    [:name {:optional true} :string]
    [:meta Meta]
    [:value :any]
    [:logs Logs]
    [:errors Errors]]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; Id
   :string

   ;; Meta
   :map

   ;; Logs
   [:vector LogEntry]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]
   ```"
  [:=> [:cat Errors] Bucket])

(def MetaFn
  "How several buckets' metadata combine: a function called with their
   metas in order (the bucket you had, then the new one; or gather's
   buckets, first to last), returning the combined meta (nil gives {}).
   - merge (the default)      later metas win on conflicting keys
   - (fn [m & _] m)           keep the first
   - (fn [& ms] (last ms))    keep the last

   Type:
   ```clojure
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; Meta
   :map
   ```"
  [:=> [:cat [:* Meta]] [:maybe Meta]])

(def LogsFn
  "How several buckets' logs combine: a function called with their log
   vectors in order (entries tagged with their bucket's :bucket), returning
   the combined Logs (nil gives []).
   - bucket.log/combine (the default)   all of them, shared history once
   - bucket.log/chronological           combine, then sorted by :time
   - (constantly [])                     none
   - (fn [& ls] (filterv p (apply bucket.log/combine ls)))   those p accepts

   Type:
   ```clojure
   [:=> [:cat [:* Logs]] [:maybe [:sequential LogEntry]]]

   ;; Logs
   [:vector LogEntry]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:=> [:cat [:* Logs]] [:maybe [:sequential LogEntry]]])

(def ErrorsFn
  "How several buckets' errors combine: a function called with their error
   vectors in order (entries tagged with their bucket's :bucket), returning
   the combined Errors (nil gives []).
   - concat (the default)                    every error of every bucket
   - (fn [& es] (first (filter seq es)))     the first failing bucket's

   Type:
   ```clojure
   [:=> [:cat [:* Errors]] [:maybe [:sequential ErrorEntry]]]

   ;; Errors
   [:vector ErrorEntry]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; Id
   :string
   ```"
  [:=> [:cat [:* Errors]] [:maybe [:sequential ErrorEntry]]])

(def ContinueIf
  "Whether pass runs its step on a bucket that has already failed: a
   predicate called with each error entry; the step runs (keeping the
   errors) when it accepts every one.
   - (constantly false) (the default)   never: skip the step, log a :warning
   - (constantly true)                  always
   - bucket.error/reported?             when every error was reported by your code

   Type:
   ```clojure
   [:=> [:cat ErrorEntry] :any]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; Id
   :string
   ```"
  [:=> [:cat ErrorEntry] :any])

(def GrabIf
  "Which arguments a lifted function (bucketize, wrap) grabs into buckets:
   a predicate called with each argument; those it accepts become (grab arg),
   the rest must already be buckets.
   - (complement bucket?) (the default)   plain values
   - (constantly false)                    none: every argument must be a bucket
   - (constantly true)                     all, buckets too, so f sees the bucket itself

   Type:
   ```clojure
   [:=> [:cat :any] :any]
   ```"
  [:=> [:cat :any] :any])

(def RecoverIf
  "Whether recover handles a failed bucket: a predicate called with each
   error entry; the handler is called when it accepts every one, else the
   bucket stays failed.
   - (constantly true) (the default)   any error
   - bucket.error/reported?            only errors your code reported, so a
                                       thrown exception (a bug) stays a failure
   - bucket.error/invalid?             only values that failed bucket/check

   Type:
   ```clojure
   [:=> [:cat ErrorEntry] :any]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; Id
   :string
   ```"
  [:=> [:cat ErrorEntry] :any])

(def ThrowIf
  "Which exceptions propagate instead of becoming the bucket's error: a
   predicate called with the exception; it propagates when it is truthy.
   - (constantly false) (the default)   none: every exception becomes the error
   - any?                               all of them
   - (fn [e] (instance? InterruptedException e))   those it accepts

   Type:
   ```clojure
   [:=> [:cat Thrown] :any]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:=> [:cat Thrown] :any])

(def FnName
  "The name a function's calls are recorded under, in its --> and <--
   lines and skip warnings: any string that isn't blank.

   Type:
   ```clojure
   [:and :string [:fn {:error/message \"should not be blank\"} not-blank?]]
   ```"
  [:and :string [:fn {:error/message "should not be blank"} not-blank?]])

(def RawEntry
  "A value of a traced call as a recording function (RecordFn) sees it:
   its arguments (:args), a line it printed (:output) or what it returned
   (:return).

   Type:
   ```clojure
   [:map
    [:kind [:enum :args :output :return]]
    [:fn :string]
    [:depth nat-int?]
    [:value :any]]
   ```"
  [:map
   [:kind [:enum :args :output :return]]
   [:fn :string]
   [:depth nat-int?]
   [:value :any]])

(def RecordFn
  "What is kept of each recorded value: given the RawEntry, it returns the
   entry to keep (changed or not, say with :limits), or nil to leave it
   out. bucket.record/standard makes the default one.

   Type:
   ```clojure
   [:=> [:cat RawEntry] [:maybe :map]]

   ;; RawEntry
   [:map
    [:kind [:enum :args :output :return]]
    [:fn :string]
    [:depth nat-int?]
    [:value :any]]
   ```"
  [:=> [:cat RawEntry] [:maybe :map]])

(def UnwrapSecrets
  "Whether a step's function gets the real text of its marked arguments
   (bucket.log.secret/mark):
   - false (the default)  they arrive still marked, printing as <redacted>,
                          so nothing can leak
   - true                 they arrive as plain values, for plain functions
                          that use a secret (an HTTP client). Logs and errors
                          still show <redacted>: the text is hidden from
                          everything recorded while the function runs, but
                          not from what it returns

   Type:
   ```clojure
   :boolean
   ```"
  :boolean)

(def Var
  "A var, such as #'my.app/f.

   Type:
   ```clojure
   [:fn {:error/message \"should be a var\"} var?]
   ```"
  [:fn {:error/message "should be a var"} var?])

(def TraceTarget
  "What trace! and with-tracing funnel: a var, or a namespace (its symbol,
   'my.app, or the namespace itself) meaning all its functions.

   Type:
   ```clojure
   [:or
    Var
    :symbol
    [:fn {:error/message \"should be a namespace\"} namespace?]]

   ;; Var
   [:fn {:error/message \"should be a var\"} var?]
   ```"
  [:or
   Var
   :symbol
   [:fn {:error/message "should be a namespace"} namespace?]])

(def OutputMode
  "Where the print functions write:
   - :both     the terminal and a file (the default)
   - :stdout   the terminal only
   - :file     a file only
   - :none     nowhere

   Type:
   ```clojure
   [:enum :both :stdout :file :none]
   ```"
  [:enum :both :stdout :file :none])

(defn keyword-options
  "The keyword arguments an options map of type `options` is given as:
   :key value pairs, in any order, each key at most as often as it is
   given.

   ```clojure
   (keyword-options [:map [:meta-fn {:optional true} MetaFn]])
   ;; => [:* [:alt [:cat [:= :meta-fn] MetaFn]]]
   ```"
  {:malli/schema [:=> [:cat [:vector :any]] [:vector :any]]}
  [options]
  (->> (rest options)
       (remove map?)
       (mapv (fn [[k & more]] [:cat [:= k] (last more)]))
       (into [:alt])
       (vector :*)))

(def PassOptions
  "bucket/pass's options:
   - :meta-fn     how this bucket's meta and the step's combine (MetaFn)
   - :continue-if whether the step runs on a failed bucket (ContinueIf)

   Type:
   ```clojure
   [:map
    [:meta-fn {:optional true} MetaFn]
    [:continue-if {:optional true} ContinueIf]]

   ;; MetaFn
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; ContinueIf
   [:=> [:cat ErrorEntry] :any]

   ;; Meta
   :map

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; Id
   :string
   ```"
  [:map
   [:meta-fn {:optional true} MetaFn]
   [:continue-if {:optional true} ContinueIf]])

(def ConsolidateOptions
  "bucket/consolidate's options:
   - :meta-fn  how the outer and inner bucket's meta combine (MetaFn)

   Type:
   ```clojure
   [:map
    [:meta-fn {:optional true} MetaFn]]

   ;; MetaFn
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; Meta
   :map
   ```"
  [:map
   [:meta-fn {:optional true} MetaFn]])

(def StepOptions
  "bucket/step's options:
   - :capture-stdout?  record what the function prints as log lines (default true)
   - :throw-if         which exceptions propagate (ThrowIf)
   - :record-fn        what is kept of each printed line (RecordFn)
   - :fn-name          the name its lines are recorded under (FnName)
   - :unwrap-secrets?  whether f gets marked arguments' real text (UnwrapSecrets)

   Type:
   ```clojure
   [:map
    [:capture-stdout? {:optional true} :boolean]
    [:throw-if {:optional true} ThrowIf]
    [:record-fn {:optional true} RecordFn]
    [:fn-name {:optional true} FnName]
    [:unwrap-secrets? {:optional true} UnwrapSecrets]]

   ;; ThrowIf
   [:=> [:cat Thrown] :any]

   ;; RecordFn
   [:=> [:cat RawEntry] [:maybe :map]]

   ;; FnName
   [:and :string [:fn {:error/message \"should not be blank\"} not-blank?]]

   ;; UnwrapSecrets
   :boolean

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; RawEntry
   [:map
    [:kind [:enum :args :output :return]]
    [:fn :string]
    [:depth nat-int?]
    [:value :any]]
   ```"
  [:map
   [:capture-stdout? {:optional true} :boolean]
   [:throw-if {:optional true} ThrowIf]
   [:record-fn {:optional true} RecordFn]
   [:fn-name {:optional true} FnName]
   [:unwrap-secrets? {:optional true} UnwrapSecrets]])

(def TraceOptions
  "bucket/trace's options:
   - :record-fn  what is kept of the arguments and the returned value (RecordFn)
   - :fn-name    the name in the --> and <-- lines (FnName)
   - :throw-if   which exceptions propagate (ThrowIf)

   Type:
   ```clojure
   [:map
    [:record-fn {:optional true} RecordFn]
    [:fn-name {:optional true} FnName]
    [:throw-if {:optional true} ThrowIf]]

   ;; RecordFn
   [:=> [:cat RawEntry] [:maybe :map]]

   ;; FnName
   [:and :string [:fn {:error/message \"should not be blank\"} not-blank?]]

   ;; ThrowIf
   [:=> [:cat Thrown] :any]

   ;; RawEntry
   [:map
    [:kind [:enum :args :output :return]]
    [:fn :string]
    [:depth nat-int?]
    [:value :any]]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:map
   [:record-fn {:optional true} RecordFn]
   [:fn-name {:optional true} FnName]
   [:throw-if {:optional true} ThrowIf]])

(def BucketizeOptions
  "bucket/bucketize's options:
   - :meta-fn     how the arguments' meta combine (MetaFn)
   - :grab-if     which arguments are grabbed into buckets (GrabIf)
   - :fn-name     the name in skip warnings (FnName)
   - :throw-if    which exceptions propagate (ThrowIf)
   - :fail-fast?  behave exactly like the plain monad's lift (default false)

   Type:
   ```clojure
   [:map
    [:meta-fn {:optional true} MetaFn]
    [:grab-if {:optional true} GrabIf]
    [:fn-name {:optional true} FnName]
    [:throw-if {:optional true} ThrowIf]
    [:fail-fast? {:optional true} :boolean]]

   ;; MetaFn
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; GrabIf
   [:=> [:cat :any] :any]

   ;; FnName
   [:and :string [:fn {:error/message \"should not be blank\"} not-blank?]]

   ;; ThrowIf
   [:=> [:cat Thrown] :any]

   ;; Meta
   :map

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:map
   [:meta-fn {:optional true} MetaFn]
   [:grab-if {:optional true} GrabIf]
   [:fn-name {:optional true} FnName]
   [:throw-if {:optional true} ThrowIf]
   [:fail-fast? {:optional true} :boolean]])

(def RecoverOptions
  "bucket/recover's options:
   - :meta-fn  how the bucket's meta and the handler's bucket's combine (MetaFn)
   - :recover-if  recover only when this accepts every error entry, such as
                  bucket.error/reported? (RecoverIf)

   Type:
   ```clojure
   [:map
    [:meta-fn {:optional true} MetaFn]
    [:recover-if {:optional true} RecoverIf]]

   ;; MetaFn
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; RecoverIf
   [:=> [:cat ErrorEntry] :any]

   ;; Meta
   :map

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; Id
   :string
   ```"
  [:map
   [:meta-fn {:optional true} MetaFn]
   [:recover-if {:optional true} RecoverIf]])

(def CheckOptions
  "bucket/check's options:
   - :explain  a function of the value saying why it is invalid; its
               result becomes the error's :data
   - :message  the error's message (default \"check failed: <predicate>\")

   Type:
   ```clojure
   [:map
    [:explain {:optional true} [:=> [:cat :any] :any]]
    [:message {:optional true} :string]]
   ```"
  [:map
   [:explain {:optional true} [:=> [:cat :any] :any]]
   [:message {:optional true} :string]])

(def GatherOptions
  "bucket/gather's and gather-with's options:
   - :logs-fn     how the buckets' logs combine (LogsFn)
   - :meta-fn     how their meta combine (MetaFn)
   - :errors-fn   how their errors combine (ErrorsFn)
   - :fail-fast?  stop at the first failure, like the plain monad's
                  sequence (default false; not with the three above)

   Type:
   ```clojure
   [:map
    [:logs-fn {:optional true} LogsFn]
    [:meta-fn {:optional true} MetaFn]
    [:errors-fn {:optional true} ErrorsFn]
    [:fail-fast? {:optional true} :boolean]]

   ;; LogsFn
   [:=> [:cat [:* Logs]] [:maybe [:sequential LogEntry]]]

   ;; MetaFn
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; ErrorsFn
   [:=> [:cat [:* Errors]] [:maybe [:sequential ErrorEntry]]]

   ;; Logs
   [:vector LogEntry]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Meta
   :map

   ;; Errors
   [:vector ErrorEntry]

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:map
   [:logs-fn {:optional true} LogsFn]
   [:meta-fn {:optional true} MetaFn]
   [:errors-fn {:optional true} ErrorsFn]
   [:fail-fast? {:optional true} :boolean]])

(def GrabOptions
  "bucket/grab's options, after the value:
   - :logs    the log entries the bucket starts with
   - :errors  its errors; any makes it a failed bucket (ErrorValue)
   - :meta    its metadata (Meta)
   - :name    its name; nil or none gives the bucket no :name

   Type:
   ```clojure
   [:map
    [:logs {:optional true} [:sequential LogEntry]]
    [:errors {:optional true} [:sequential ErrorValue]]
    [:meta {:optional true} Meta]
    [:name {:optional true} [:maybe :string]]]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} [:enum :enter :args :output :return :exit :skip]]
    [:fn {:optional true} :string]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; ErrorValue
   :any

   ;; Meta
   :map

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:map
   [:logs {:optional true} [:sequential LogEntry]]
   [:errors {:optional true} [:sequential ErrorValue]]
   [:meta {:optional true} Meta]
   [:name {:optional true} [:maybe :string]]])

(def PrintOptions
  "bucket/print's options:
   - :out         where it goes (OutputMode)
   - :dir         the directory of the file
   - :name        the base of the file name (default the bucket's :name, else :id)
   - :timestamp?  start the file name with a timestamp (default true)

   Type:
   ```clojure
   [:map
    [:out {:optional true} OutputMode]
    [:dir {:optional true} :string]
    [:name {:optional true} :string]
    [:timestamp? {:optional true} :boolean]]

   ;; OutputMode
   [:enum :both :stdout :file :none]
   ```"
  [:map
   [:out {:optional true} OutputMode]
   [:dir {:optional true} :string]
   [:name {:optional true} :string]
   [:timestamp? {:optional true} :boolean]])

(def FillOptions
  "bucket/fill's options, a map given first:
   - :capture-stdout?  record what is printed as log lines (default true)
   - :throw-if         which exceptions propagate (ThrowIf)
   - :record-fn        what is kept of each recorded value (RecordFn)
   - :name             the new bucket's name
   - :meta             the new bucket's metadata (Meta)

   Type:
   ```clojure
   [:map
    [:capture-stdout? {:optional true} :boolean]
    [:throw-if {:optional true} ThrowIf]
    [:record-fn {:optional true} RecordFn]
    [:name {:optional true} :string]
    [:meta {:optional true} Meta]]

   ;; ThrowIf
   [:=> [:cat Thrown] :any]

   ;; RecordFn
   [:=> [:cat RawEntry] [:maybe :map]]

   ;; Meta
   :map

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; RawEntry
   [:map
    [:kind [:enum :args :output :return]]
    [:fn :string]
    [:depth nat-int?]
    [:value :any]]
   ```"
  [:map
   [:capture-stdout? {:optional true} :boolean]
   [:throw-if {:optional true} ThrowIf]
   [:record-fn {:optional true} RecordFn]
   [:name {:optional true} :string]
   [:meta {:optional true} Meta]])
