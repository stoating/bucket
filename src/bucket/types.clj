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

(defn regex?
  "Is `x` a regular expression (a java.util.regex.Pattern), as #\"...\" makes?"
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (instance? java.util.regex.Pattern x))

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

(def RecordedKind
  "What a recorded log entry stands for:
   - :enter   the --> line, a traced call starting
   - :args    its arguments
   - :output  a line it printed
   - :return  what it returned
   - :exit    the <-- line, the call ending
   - :skip    a step skipped because the bucket had failed

   Type:
   ```clojure
   [:enum :enter :args :output :return :exit :skip]
   ```"
  [:enum :enter :args :output :return :exit :skip])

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
   - :fn      on recorded entries: the function's name (nil for a line
              fill recorded outside any traced call)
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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
   [:kind {:optional true} RecordedKind]
   [:fn {:optional true} [:maybe :string]]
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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]
   ```"
  [:=> [:cat Errors] Bucket])

(def MonadInstance
  "A monad instance: the object that implements monad/Monad (and perhaps
   monad.error/MonadError and monad.writer/MonadWriter), passed first to
   every monad operation. bucket.monad's instance is one.

   Type:
   ```clojure
   :some
   ```"
  :some)

(def Arrow
  "A Kleisli arrow: a function of one plain value returning a monadic
   value, as bind takes.

   Type:
   ```clojure
   [:=> [:cat :any] :any]
   ```"
  [:=> [:cat :any] :any])

(def Attempted
  "What an attempt returns: [value nil] when the call returned, [nil
   exception] when it threw something that was caught.

   Type:
   ```clojure
   [:tuple :any [:maybe Thrown]]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:tuple :any [:maybe Thrown]])

(def AttemptFn
  "Runs a call and decides what is caught: called with a thunk, returns
   [value nil] or [nil exception] (Attempted). monad.error/attempt catches
   every Exception; bucket.core.type/attempt-fn makes one from :throw-if.

   Type:
   ```clojure
   [:=> [:cat Thunk] Attempted]

   ;; Thunk
   [:=> [:cat] :any]

   ;; Attempted
   [:tuple :any [:maybe Thrown]]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:=> [:cat Thunk] Attempted])

(def TraceEvent
  "One event of a traced call, in the order they happen:
   - [:enter name]          before anything else
   - [:args args]           the argument list
   - [:output line]         each line the function printed
   - [:return value]        its value, unless the call failed
   - [:exit name failure]   last, with the failure or nil

   Type:
   ```clojure
   [:or
    [:tuple [:= :enter] :string]
    [:tuple [:= :args] [:maybe [:sequential :any]]]
    [:tuple [:= :output] :string]
    [:tuple [:= :return] :any]
    [:tuple [:= :exit] :string :any]]
   ```"
  [:or
   [:tuple [:= :enter] :string]
   [:tuple [:= :args] [:maybe [:sequential :any]]]
   [:tuple [:= :output] :string]
   [:tuple [:= :return] :any]
   [:tuple [:= :exit] :string :any]])

(def InstrumentOptions
  "monad.instrument/instrument's options (a map):
   - :attempt  runs the call and decides what is caught (AttemptFn)

   Type:
   ```clojure
   [:map
    [:attempt {:optional true} AttemptFn]]

   ;; AttemptFn
   [:=> [:cat Thunk] Attempted]

   ;; Thunk
   [:=> [:cat] :any]

   ;; Attempted
   [:tuple :any [:maybe Thrown]]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:map
   [:attempt {:optional true} AttemptFn]])

(def TracedOptions
  "monad.instrument/traced's options (a map):
   - :name             the name in the :enter and :exit events
   - :entry            the log entry for an event, or nil to record nothing
   - :around           calls (run args) and returns what it returns
   - :result           puts the function's return value into the monad
   - :capture-stdout?  record what the function prints instead of printing it
   - :attempt          runs the call and decides what is caught (AttemptFn)

   Type:
   ```clojure
   [:map
    [:name {:optional true} :string]
    [:entry {:optional true} [:=> [:cat TraceEvent] :any]]
    [:around {:optional true} [:=> [:cat AnyFn [:maybe [:sequential :any]]] :any]]
    [:result {:optional true} Arrow]
    [:capture-stdout? {:optional true} :boolean]
    [:attempt {:optional true} AttemptFn]]

   ;; TraceEvent
   [:or
    [:tuple [:= :enter] :string]
    [:tuple [:= :args] [:maybe [:sequential :any]]]
    [:tuple [:= :output] :string]
    [:tuple [:= :return] :any]
    [:tuple [:= :exit] :string :any]]

   ;; AnyFn
   [:=> [:cat [:* :any]] :any]

   ;; Arrow
   [:=> [:cat :any] :any]

   ;; AttemptFn
   [:=> [:cat Thunk] Attempted]

   ;; Thunk
   [:=> [:cat] :any]

   ;; Attempted
   [:tuple :any [:maybe Thrown]]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:map
   [:name {:optional true} :string]
   [:entry {:optional true} [:=> [:cat TraceEvent] :any]]
   [:around {:optional true} [:=> [:cat AnyFn [:maybe [:sequential :any]]] :any]]
   [:result {:optional true} Arrow]
   [:capture-stdout? {:optional true} :boolean]
   [:attempt {:optional true} AttemptFn]])

(def EntriesFn
  "A function of a vector of entries (log or error alike) returning the
   entries to show: what log and error functions are built from (see
   bucket.util.entries). Entries it returns may carry keys of its own
   (:indent, :note).

   Type:
   ```clojure
   [:=> [:cat [:sequential :map]] [:vector :map]]
   ```"
  [:=> [:cat [:sequential :map]] [:vector :map]])

(def OptionCheck
  "How one option is checked: called with the operation's name and the
   option's value, it throws when the value is wrong and otherwise returns
   anything.

   Type:
   ```clojure
   [:=> [:cat :string :any] :any]
   ```"
  [:=> [:cat :string :any] :any])

(def LogSink
  "Where log functions read and add entries: a vector of log entries, or a
   bucket (any map with a :logs vector). nil reads as no entries.

   Type:
   ```clojure
   [:maybe [:or [:map [:logs [:sequential LogEntry]]] [:sequential LogEntry]]]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:maybe [:or [:map [:logs [:sequential LogEntry]]] [:sequential LogEntry]]])

(def LogFn
  "A log function: called with the log entries, returns the ones to print,
   changed or fewer. bucket.log/standard, pipeline, each, without, only,
   limited, render and indented make or are ones.

   Type:
   ```clojure
   [:=> [:cat [:sequential LogEntry]] [:sequential LogEntry]]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:=> [:cat [:sequential LogEntry]] [:sequential LogEntry]])

(def Regex
  "A regular expression, as #\"...\" makes.

   Type:
   ```clojure
   [:fn {:error/message \"should be a regex\"} regex?]
   ```"
  [:fn {:error/message "should be a regex"} regex?])

(def Limits
  "Size limits for logged values (bucket.log.limit); nil turns one off:
   - :max-items   items shown of each collection (default 25)
   - :max-depth   how deep collections are shown (default 6)
   - :max-string  characters of each string (default 200)
   - :max-lines   lines of the whole printed value (default 40)
   - :max-chars   characters of the whole printed value (default 4000)
   - :realize     how much of a lazy sequence is realized to show it:
                  :never (only what already is, the default), :shown, :all

   Type:
   ```clojure
   [:map
    [:max-items {:optional true} [:maybe pos-int?]]
    [:max-depth {:optional true} [:maybe pos-int?]]
    [:max-string {:optional true} [:maybe pos-int?]]
    [:max-lines {:optional true} [:maybe pos-int?]]
    [:max-chars {:optional true} [:maybe pos-int?]]
    [:realize {:optional true} [:enum :never :shown :all]]]
   ```"
  [:map
   [:max-items {:optional true} [:maybe pos-int?]]
   [:max-depth {:optional true} [:maybe pos-int?]]
   [:max-string {:optional true} [:maybe pos-int?]]
   [:max-lines {:optional true} [:maybe pos-int?]]
   [:max-chars {:optional true} [:maybe pos-int?]]
   [:realize {:optional true} [:enum :never :shown :all]]])

(def LimitsOverride
  "Limits laid over others: a map of the ones that change (Limits), or
   false for no size limits at all.

   Type:
   ```clojure
   [:or [:= false] Limits]

   ;; Limits
   [:map
    [:max-items {:optional true} [:maybe pos-int?]]
    [:max-depth {:optional true} [:maybe pos-int?]]
    [:max-string {:optional true} [:maybe pos-int?]]
    [:max-lines {:optional true} [:maybe pos-int?]]
    [:max-chars {:optional true} [:maybe pos-int?]]
    [:realize {:optional true} [:enum :never :shown :all]]]
   ```"
  [:or [:= false] Limits])

(def FilterCriteria
  "bucket.log/filter's and only's criteria, each [comparison target]; an
   entry is kept when it meets every one given:
   - :level  [:lte | :gte | :eq  Level], from :debug up to :critical
   - :depth  [:lte | :gte | :eq  n]; entries without :depth count as 0
   - :time   [:lte | :gte | :eq  t], t an Instant or epoch millis (nil: now)
   - :value  [:eq | :neq  regex], the message matches or doesn't; a string
             is turned into a regex

   Type:
   ```clojure
   [:map
    [:level {:optional true} [:tuple [:enum :lte :gte :eq] Level]]
    [:depth {:optional true} [:tuple [:enum :lte :gte :eq] nat-int?]]
    [:time {:optional true} [:tuple [:enum :lte :gte :eq] [:maybe Time]]]
    [:value {:optional true} [:tuple [:enum :eq :neq] [:or :string Regex]]]]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; Time
   [:or int? inst?]

   ;; Regex
   [:fn {:error/message \"should be a regex\"} regex?]
   ```"
  [:map
   [:level {:optional true} [:tuple [:enum :lte :gte :eq] Level]]
   [:depth {:optional true} [:tuple [:enum :lte :gte :eq] nat-int?]]
   [:time {:optional true} [:tuple [:enum :lte :gte :eq] [:maybe Time]]]
   [:value {:optional true} [:tuple [:enum :eq :neq] [:or :string Regex]]]])

(def LogOptions
  "bucket.log/log's options, after the message:
   - :level           its Level (default :info)
   - :depth           its nesting level (default: from the entries before)
   - :check-secrets?  replace a text message that looks password-like with
                      \"* log redacted *\" (in data, only what looks secret
                      becomes <redacted>): true (strict, parts of words
                      count) | :lenient (whole secret words only) | false
                      (default)
   - :call            marks the start or end of a traced call (CallMarker)

   Type:
   ```clojure
   [:map
    [:level {:optional true} Level]
    [:depth {:optional true} nat-int?]
    [:check-secrets? {:optional true} [:or :boolean [:= :lenient]]]
    [:call {:optional true} CallMarker]]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]
   ```"
  [:map
   [:level {:optional true} Level]
   [:depth {:optional true} nat-int?]
   [:check-secrets? {:optional true} [:or :boolean [:= :lenient]]]
   [:call {:optional true} CallMarker]])

(def LevelLogOptions
  "The options of bucket.log/debug, info, warning, error and critical:
   log's, but :level (it is in the name).

   Type:
   ```clojure
   [:map
    [:depth {:optional true} nat-int?]
    [:check-secrets? {:optional true} [:or :boolean [:= :lenient]]]
    [:call {:optional true} CallMarker]]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]
   ```"
  [:map
   [:depth {:optional true} nat-int?]
   [:check-secrets? {:optional true} [:or :boolean [:= :lenient]]]
   [:call {:optional true} CallMarker]])

(def CallPlace
  "Where a traced call's entries go, worked out when it starts
   (bucket.wrap.entries/layout):
   - :call-depth       the depth of its --> and <-- lines
   - :body-depth       the depth of what happens inside it, one deeper
   - :caller           the traced function it was called from, or nil
   - :returned-inside  an atom: what its last nested traced call returned
   - :caller-returns   the caller's such atom, to hand its own value up to

   Type:
   ```clojure
   [:map
    [:call-depth nat-int?]
    [:body-depth nat-int?]
    [:caller [:maybe :string]]
    [:returned-inside :any]
    [:caller-returns :any]]
   ```"
  [:map
   [:call-depth nat-int?]
   [:body-depth nat-int?]
   [:caller [:maybe :string]]
   [:returned-inside :any]
   [:caller-returns :any]])

(def ExportFormat
  "A structured format of bucket.export, one JSON object per line:
   - :json-lines  bucket's own fields
   - :ecs         Elastic Common Schema
   - :otel        OpenTelemetry (OTLP JSON)

   Type:
   ```clojure
   [:enum :json-lines :ecs :otel]
   ```"
  [:enum :json-lines :ecs :otel])

(def ExportData
  "What bucket.export makes: the JSON objects of :json-lines or :ecs, one
   per line, or the one OpenTelemetry document of :otel (nil when there is
   nothing to export).

   Type:
   ```clojure
   [:maybe [:or :map [:vector :map]]]
   ```"
  [:maybe [:or :map [:vector :map]]])

(def BucketIdentity
  "Which bucket an exported record comes from: its :id, and its :name when
   it has one.

   Type:
   ```clojure
   [:map
    [:id Id]
    [:name {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:map
   [:id Id]
   [:name {:optional true} :string]])

(def ErrorFields
  "An error entry as exported (bucket.export.record/error-fields), secrets
   redacted:
   - :message      the exception's message, or the entry's description
   - :kind         ErrorKind
   - :type         the exception's class
   - :stack-trace  its stack trace
   - :data         the entry's :data, as EDN text
   - :ex-data      the exception's ex-data, as EDN text

   Type:
   ```clojure
   [:map
    [:message [:maybe :string]]
    [:kind {:optional true} ErrorKind]
    [:type {:optional true} :string]
    [:stack-trace {:optional true} [:maybe :string]]
    [:data {:optional true} :string]
    [:ex-data {:optional true} :string]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]
   ```"
  [:map
   [:message [:maybe :string]]
   [:kind {:optional true} ErrorKind]
   [:type {:optional true} :string]
   [:stack-trace {:optional true} [:maybe :string]]
   [:data {:optional true} :string]
   [:ex-data {:optional true} :string]])

(def ExportRecord
  "A log entry or an error the way every export format starts from
   (bucket.export.record):
   - :time      when (Time)
   - :level     Level
   - :message   the entry's value, or the error's description
   - :depth     the entry's nesting level
   - :source    the Id of the bucket an entry came from, once moved
   - :call      the entry's CallMarker
   - :error     an error's ErrorFields
   - :bucket    the bucket it belongs to (BucketIdentity)
   - :trace-id  the bucket's trace, and :span-id the call it belongs to

   Type:
   ```clojure
   [:map
    [:time Time]
    [:level Level]
    [:message :any]
    [:depth {:optional true} nat-int?]
    [:source {:optional true} Id]
    [:call {:optional true} CallMarker]
    [:error {:optional true} ErrorFields]
    [:bucket {:optional true} BucketIdentity]
    [:trace-id {:optional true} :string]
    [:span-id {:optional true} [:maybe :string]]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; Id
   :string

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; ErrorFields
   [:map
    [:message [:maybe :string]]
    [:kind {:optional true} ErrorKind]
    [:type {:optional true} :string]
    [:stack-trace {:optional true} [:maybe :string]]
    [:data {:optional true} :string]
    [:ex-data {:optional true} :string]]

   ;; BucketIdentity
   [:map
    [:id Id]
    [:name {:optional true} :string]]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]
   ```"
  [:map
   [:time Time]
   [:level Level]
   [:message :any]
   [:depth {:optional true} nat-int?]
   [:source {:optional true} Id]
   [:call {:optional true} CallMarker]
   [:error {:optional true} ErrorFields]
   [:bucket {:optional true} BucketIdentity]
   [:trace-id {:optional true} :string]
   [:span-id {:optional true} [:maybe :string]]])

(def SpanEvent
  "A log entry inside a span: its time, level and message.

   Type:
   ```clojure
   [:map
    [:time Time]
    [:level Level]
    [:message :any]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]
   ```"
  [:map
   [:time Time]
   [:level Level]
   [:message :any]])

(def Span
  "One traced call, or a bucket's root, as bucket.export.span rebuilds it:
   - :span-id    its id; :parent-id the span it was called from
   - :name       the function's name (the root: the bucket's name)
   - :start      when it started; :end when it ended
   - :error      why it failed, when it did
   - :events     the log entries inside it (SpanEvent)

   Type:
   ```clojure
   [:map
    [:span-id :string]
    [:parent-id {:optional true} :string]
    [:name [:maybe :string]]
    [:start Time]
    [:end {:optional true} Time]
    [:error {:optional true} [:maybe :string]]
    [:events [:vector SpanEvent]]]

   ;; Time
   [:or int? inst?]

   ;; SpanEvent
   [:map
    [:time Time]
    [:level Level]
    [:message :any]]

   ;; Level
   [:enum :debug :info :warning :error :critical]
   ```"
  [:map
   [:span-id :string]
   [:parent-id {:optional true} :string]
   [:name [:maybe :string]]
   [:start Time]
   [:end {:optional true} Time]
   [:error {:optional true} [:maybe :string]]
   [:events [:vector SpanEvent]]])

(def SpanWalk
  "A bucket's logs as spans (bucket.export.span/walk):
   - :trace-id  the bucket's trace
   - :root      the bucket itself (Span)
   - :calls     each traced call, in the order they started (Span)
   - :owners    for each log entry, the id of the span it belongs to

   Type:
   ```clojure
   [:map
    [:trace-id :string]
    [:root Span]
    [:calls [:vector Span]]
    [:owners [:vector :string]]]

   ;; Span
   [:map
    [:span-id :string]
    [:parent-id {:optional true} :string]
    [:name [:maybe :string]]
    [:start Time]
    [:end {:optional true} Time]
    [:error {:optional true} [:maybe :string]]
    [:events [:vector SpanEvent]]]

   ;; Time
   [:or int? inst?]

   ;; SpanEvent
   [:map
    [:time Time]
    [:level Level]
    [:message :any]]

   ;; Level
   [:enum :debug :info :warning :error :critical]
   ```"
  [:map
   [:trace-id :string]
   [:root Span]
   [:calls [:vector Span]]
   [:owners [:vector :string]]])

(def SpanWalkState
  "Where bucket.export.span's walk through the logs has got to:
   - :root-id      the root span's id
   - :stack        the ids of the calls open now, innermost last
   - :spans        every span so far, by id (Span)
   - :order        their ids, in the order they started
   - :owners       for each entry so far, the id of its span
   - :root-events  the entries outside any call (SpanEvent)

   Type:
   ```clojure
   [:map
    [:root-id :string]
    [:stack [:vector :string]]
    [:spans [:map-of :string Span]]
    [:order [:vector :string]]
    [:owners [:vector :string]]
    [:root-events [:vector SpanEvent]]]

   ;; Span
   [:map
    [:span-id :string]
    [:parent-id {:optional true} :string]
    [:name [:maybe :string]]
    [:start Time]
    [:end {:optional true} Time]
    [:error {:optional true} [:maybe :string]]
    [:events [:vector SpanEvent]]]

   ;; SpanEvent
   [:map
    [:time Time]
    [:level Level]
    [:message :any]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]
   ```"
  [:map
   [:root-id :string]
   [:stack [:vector :string]]
   [:spans [:map-of :string Span]]
   [:order [:vector :string]]
   [:owners [:vector :string]]
   [:root-events [:vector SpanEvent]]])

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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

(def Strategies
  "How several buckets' :meta, :logs and :errors combine (see
   bucket.core.strategy): any of :meta-fn (MetaFn), :logs-fn (LogsFn) and
   :errors-fn (ErrorsFn); the default for each not given. Other keys, the
   rest of a function's options, are left alone.

   Type:
   ```clojure
   [:map
    [:meta-fn {:optional true} [:maybe MetaFn]]
    [:logs-fn {:optional true} [:maybe LogsFn]]
    [:errors-fn {:optional true} [:maybe ErrorsFn]]]

   ;; MetaFn
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; LogsFn
   [:=> [:cat [:* Logs]] [:maybe [:sequential LogEntry]]]

   ;; ErrorsFn
   [:=> [:cat [:* Errors]] [:maybe [:sequential ErrorEntry]]]

   ;; Meta
   :map

   ;; Logs
   [:vector LogEntry]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
   [:meta-fn {:optional true} [:maybe MetaFn]]
   [:logs-fn {:optional true} [:maybe LogsFn]]
   [:errors-fn {:optional true} [:maybe ErrorsFn]]])

(def Combined
  "Several buckets' :meta, :logs and :errors, combined.

   Type:
   ```clojure
   [:map
    [:meta Meta]
    [:logs Logs]
    [:errors Errors]]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
   [:meta Meta]
   [:logs Logs]
   [:errors Errors]])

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
    [:fn [:maybe :string]]
    [:depth nat-int?]
    [:value :any]]
   ```"
  [:map
   [:kind [:enum :args :output :return]]
   [:fn [:maybe :string]]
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
    [:fn [:maybe :string]]
    [:depth nat-int?]
    [:value :any]]
   ```"
  [:=> [:cat RawEntry] [:maybe :map]])

(def Streamer
  "fill's streaming (bucket.wrap.collect.stream/streamer): called with log
   entries, it hands each one not handed on yet to fill's :stream-fn; with
   entries and their copies, it counts the copies of those handed on as
   handed on.

   Type:
   ```clojure
   [:=> [:cat [:sequential LogEntry] [:? [:sequential LogEntry]]] :nil]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:=> [:cat [:sequential LogEntry] [:? [:sequential LogEntry]]] :nil])

(def FillTrace
  "What fill collects while its call runs (bucket.wrap.collect):
   - :logs       an atom holding the log entries recorded so far
   - :opts       fill's options (FillOptions)
   - :record-fn  what is kept of each recorded value (RecordFn), or nil
   - :seen       an atom holding the exceptions already logged
   - :stream     when fill was given a :stream-fn, the streamer made from it
                 (Streamer)

   Type:
   ```clojure
   [:map
    [:logs :any]
    [:opts :map]
    [:record-fn [:maybe RecordFn]]
    [:seen :any]
    [:stream {:optional true} Streamer]]

   ;; RecordFn
   [:=> [:cat RawEntry] [:maybe :map]]

   ;; Streamer
   [:=> [:cat [:sequential LogEntry] [:? [:sequential LogEntry]]] :nil]

   ;; RawEntry
   [:map
    [:kind [:enum :args :output :return]]
    [:fn [:maybe :string]]
    [:depth nat-int?]
    [:value :any]]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:map
   [:logs :any]
   [:opts :map]
   [:record-fn [:maybe RecordFn]]
   [:seen :any]
   [:stream {:optional true} Streamer]])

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

(def Namespace
  "A namespace object, as (the-ns 'my.app) returns.

   Type:
   ```clojure
   [:fn {:error/message \"should be a namespace\"} namespace?]
   ```"
  [:fn {:error/message "should be a namespace"} namespace?])

(def TraceTarget
  "What trace! and with-tracing funnel: a var, or a namespace (its symbol,
   'my.app, or the namespace itself) meaning all its functions.

   Type:
   ```clojure
   [:or
    Var
    :symbol
    Namespace]

   ;; Var
   [:fn {:error/message \"should be a var\"} var?]

   ;; Namespace
   [:fn {:error/message \"should be a namespace\"} namespace?]
   ```"
  [:or
   Var
   :symbol
   Namespace])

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

(def ErrorSink
  "Where errors are read from: a bucket, or a vector of errors (nil: none).

   Type:
   ```clojure
   [:maybe [:or Bucket [:sequential ErrorValue]]]

   ;; Bucket
   [:map
    [:id Id]
    [:name {:optional true} :string]
    [:meta Meta]
    [:value :any]
    [:logs Logs]
    [:errors Errors]]

   ;; ErrorValue
   :any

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
  [:maybe [:or Bucket [:sequential ErrorValue]]])

(def ErrorFn
  "An error function: called with the error entries, returns the ones to
   print, changed or fewer. bucket.error/standard, without, frames, each and
   pipeline make them.

   Type:
   ```clojure
   [:=> [:cat Errors] [:sequential ErrorValue]]

   ;; Errors
   [:vector ErrorEntry]

   ;; ErrorValue
   :any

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
  [:=> [:cat Errors] [:sequential ErrorValue]])

(def MaxFrames
  "How many frames of each stack trace are printed: a whole number, or :all.

   Type:
   ```clojure
   [:or nat-int? [:= :all]]
   ```"
  [:or nat-int? [:= :all]])

(def ExitStatus
  "A process exit status, 0 to 255.

   Type:
   ```clojure
   [:int {:min 0 :max 255}]
   ```"
  [:int {:min 0 :max 255}])

(def Format
  "How logs or errors are written:
   - :text        readable lines (the default)
   - :json-lines  one JSON object per line (bucket.export)
   - :ecs         one Elastic Common Schema document per line
   - :otel        one OpenTelemetry record per line

   Type:
   ```clojure
   [:enum :text :json-lines :ecs :otel]
   ```"
  [:enum :text :json-lines :ecs :otel])

(defn keyword-options
  "The keyword arguments an options map of type `options` is given as:
   :key value pairs, in any order, or the options map alone (see
   bucket.opts/keyword-args).

   ```clojure
   (keyword-options [:map [:meta-fn {:optional true} MetaFn]])
   ;; => [:alt
   ;;     [:* [:alt [:cat [:= :meta-fn] MetaFn]]]
   ;;     [:cat [:map [:meta-fn {:optional true} MetaFn]]]]
   ```"
  {:malli/schema [:=> [:cat [:vector :any]] [:vector :any]]}
  [options]
  [:alt
   (->> (rest options)
        (remove map?)
        (mapv (fn [[k & more]] [:cat [:= k] (last more)]))
        (into [:alt])
        (vector :*))
   [:cat options]])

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
    [:fn [:maybe :string]]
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
    [:fn [:maybe :string]]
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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
   - :stream-fn        called with each log entry as soon as it is final
   - :name             the new bucket's name
   - :meta             the new bucket's metadata (Meta)

   Type:
   ```clojure
   [:map
    [:capture-stdout? {:optional true} :boolean]
    [:throw-if {:optional true} ThrowIf]
    [:record-fn {:optional true} RecordFn]
    [:stream-fn {:optional true} [:=> [:cat LogEntry] :any]]
    [:name {:optional true} :string]
    [:meta {:optional true} Meta]]

   ;; ThrowIf
   [:=> [:cat Thrown] :any]

   ;; RecordFn
   [:=> [:cat RawEntry] [:maybe :map]]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Meta
   :map

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; RawEntry
   [:map
    [:kind [:enum :args :output :return]]
    [:fn [:maybe :string]]
    [:depth nat-int?]
    [:value :any]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:map
   [:capture-stdout? {:optional true} :boolean]
   [:throw-if {:optional true} ThrowIf]
   [:record-fn {:optional true} RecordFn]
   [:stream-fn {:optional true} [:=> [:cat LogEntry] :any]]
   [:name {:optional true} :string]
   [:meta {:optional true} Meta]])

(def ErrorStandardOptions
  "bucket.error/standard's options:
   - :max-frames  frames of each stack trace printed (MaxFrames, default 5)

   Type:
   ```clojure
   [:map
    [:max-frames {:optional true} MaxFrames]]

   ;; MaxFrames
   [:or nat-int? [:= :all]]
   ```"
  [:map
   [:max-frames {:optional true} MaxFrames]])

(def HandleOptions
  "bucket.error/handle's options, after the sink:
   - :out         where the report goes (OutputMode, default :both)
   - :dir         the directory of the file
   - :name        the base of the file name
   - :timestamp?  start the file name with a timestamp (default true)
   - :error-exit  when there are errors, end the process with this status
                  (ExitStatus); nil (the default) keeps running
   - :format      how the errors are written (Format, default :text)
   - :error-fn    what of the errors is printed (ErrorFn)

   Type:
   ```clojure
   [:map
    [:out {:optional true} OutputMode]
    [:dir {:optional true} :string]
    [:name {:optional true} [:maybe :string]]
    [:timestamp? {:optional true} :boolean]
    [:error-exit {:optional true} [:maybe ExitStatus]]
    [:format {:optional true} Format]
    [:error-fn {:optional true} [:maybe ErrorFn]]]

   ;; OutputMode
   [:enum :both :stdout :file :none]

   ;; ExitStatus
   [:int {:min 0 :max 255}]

   ;; Format
   [:enum :text :json-lines :ecs :otel]

   ;; ErrorFn
   [:=> [:cat Errors] [:sequential ErrorValue]]

   ;; Errors
   [:vector ErrorEntry]

   ;; ErrorValue
   :any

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
   [:out {:optional true} OutputMode]
   [:dir {:optional true} :string]
   [:name {:optional true} [:maybe :string]]
   [:timestamp? {:optional true} :boolean]
   [:error-exit {:optional true} [:maybe ExitStatus]]
   [:format {:optional true} Format]
   [:error-fn {:optional true} [:maybe ErrorFn]]])

(def LineFns
  "How the --> and <-- lines of a traced call are made (bucket.log.line):
   - :enter-fn  the text of the --> line, from the :enter entry
   - :exit-fn   the text of the <-- line, from the :exit entry
   Each defaults to bucket.log's enter-line or exit-line.

   Type:
   ```clojure
   [:map
    [:enter-fn {:optional true} [:=> [:cat LogEntry] :string]]
    [:exit-fn {:optional true} [:=> [:cat LogEntry] :string]]]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:map
   [:enter-fn {:optional true} [:=> [:cat LogEntry] :string]]
   [:exit-fn {:optional true} [:=> [:cat LogEntry] :string]]])

(def LogStandardOptions
  "bucket.log/standard's options:
   - :limits        size limits for the args: and returning: lines
                    (LimitsOverride), or per line {:args ... :return ...}
   - :note-passed?  show \"(passing previous result)\" for a value a call only
                    hands up (default true)
   - :spacing       spaces per nesting level in text lines (default 4)
   - :enter-fn      the text of a traced call's --> line, from its :enter
                    entry (default bucket.log/enter-line: --> f)
   - :exit-fn       the text of its <-- line, from its :exit entry (default
                    bucket.log/exit-line: <-- f (caller, threw))

   Type:
   ```clojure
   [:map
    [:limits {:optional true} [:or
                               LimitsOverride
                               [:map
                                [:args {:optional true} LimitsOverride]
                                [:return {:optional true} LimitsOverride]]]]
    [:note-passed? {:optional true} :boolean]
    [:spacing {:optional true} nat-int?]
    [:enter-fn {:optional true} [:=> [:cat LogEntry] :string]]
    [:exit-fn {:optional true} [:=> [:cat LogEntry] :string]]]

   ;; LimitsOverride
   [:or [:= false] Limits]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Limits
   [:map
    [:max-items {:optional true} [:maybe pos-int?]]
    [:max-depth {:optional true} [:maybe pos-int?]]
    [:max-string {:optional true} [:maybe pos-int?]]
    [:max-lines {:optional true} [:maybe pos-int?]]
    [:max-chars {:optional true} [:maybe pos-int?]]
    [:realize {:optional true} [:enum :never :shown :all]]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:map
   [:limits {:optional true} [:or
                              LimitsOverride
                              [:map
                               [:args {:optional true} LimitsOverride]
                               [:return {:optional true} LimitsOverride]]]]
   [:note-passed? {:optional true} :boolean]
   [:spacing {:optional true} nat-int?]
   [:enter-fn {:optional true} [:=> [:cat LogEntry] :string]]
   [:exit-fn {:optional true} [:=> [:cat LogEntry] :string]]])

(def LogPrintOptions
  "bucket.log/print's options, after the sink:
   - :out         where the logs go (OutputMode, default :both)
   - :dir         the directory of the file
   - :name        the base of the file name
   - :timestamp?  start the file name with a timestamp (default true)
   - :format      how the entries are written (Format, default :text)
   - :log-fn      what of the entries is printed (LogFn, default (standard))

   Type:
   ```clojure
   [:map
    [:out {:optional true} OutputMode]
    [:dir {:optional true} :string]
    [:name {:optional true} [:maybe :string]]
    [:timestamp? {:optional true} :boolean]
    [:format {:optional true} Format]
    [:log-fn {:optional true} [:maybe LogFn]]]

   ;; OutputMode
   [:enum :both :stdout :file :none]

   ;; Format
   [:enum :text :json-lines :ecs :otel]

   ;; LogFn
   [:=> [:cat [:sequential LogEntry]] [:sequential LogEntry]]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string
   ```"
  [:map
   [:out {:optional true} OutputMode]
   [:dir {:optional true} :string]
   [:name {:optional true} [:maybe :string]]
   [:timestamp? {:optional true} :boolean]
   [:format {:optional true} Format]
   [:log-fn {:optional true} [:maybe LogFn]]])

(def WrapOptions
  "bucket.wrap/wrap's and wrap-ns's options, a map given first:
   - :capture-stdout?  record what the function prints as log lines (default true)
   - :throw-if         which exceptions propagate (ThrowIf)
   - :record-fn        what is kept of each argument list, printed line and
                       returned value (RecordFn)
   - :fn-name          the name its lines are recorded under (FnName)
   - :unwrap-secrets?  whether f gets marked arguments' real text (UnwrapSecrets)
   - :meta-fn          how the arguments' metas combine (MetaFn)
   - :grab-if          which arguments are grabbed into buckets (GrabIf)

   Type:
   ```clojure
   [:map
    [:capture-stdout? {:optional true} :boolean]
    [:throw-if {:optional true} ThrowIf]
    [:record-fn {:optional true} [:maybe RecordFn]]
    [:fn-name {:optional true} FnName]
    [:unwrap-secrets? {:optional true} UnwrapSecrets]
    [:meta-fn {:optional true} MetaFn]
    [:grab-if {:optional true} GrabIf]]

   ;; ThrowIf
   [:=> [:cat Thrown] :any]

   ;; RecordFn
   [:=> [:cat RawEntry] [:maybe :map]]

   ;; FnName
   [:and :string [:fn {:error/message \"should not be blank\"} not-blank?]]

   ;; UnwrapSecrets
   :boolean

   ;; MetaFn
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; GrabIf
   [:=> [:cat :any] :any]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]

   ;; RawEntry
   [:map
    [:kind [:enum :args :output :return]]
    [:fn [:maybe :string]]
    [:depth nat-int?]
    [:value :any]]

   ;; Meta
   :map
   ```"
  [:map
   [:capture-stdout? {:optional true} :boolean]
   [:throw-if {:optional true} ThrowIf]
   [:record-fn {:optional true} [:maybe RecordFn]]
   [:fn-name {:optional true} FnName]
   [:unwrap-secrets? {:optional true} UnwrapSecrets]
   [:meta-fn {:optional true} MetaFn]
   [:grab-if {:optional true} GrabIf]])

(def RecordStandardOptions
  "bucket.record/standard's options:
   - :args?    keep argument lists (default true)
   - :output?  keep printed lines (default true)
   - :return?  keep returned values (default true)
   - :limits   size limits for the values kept (LimitsOverride), or per kind
               {:args ... :output ... :return ...}

   Type:
   ```clojure
   [:map
    [:args? {:optional true} :boolean]
    [:output? {:optional true} :boolean]
    [:return? {:optional true} :boolean]
    [:limits {:optional true} [:or
                               LimitsOverride
                               [:map
                                [:args {:optional true} LimitsOverride]
                                [:output {:optional true} LimitsOverride]
                                [:return {:optional true} LimitsOverride]]]]]

   ;; LimitsOverride
   [:or [:= false] Limits]

   ;; Limits
   [:map
    [:max-items {:optional true} [:maybe pos-int?]]
    [:max-depth {:optional true} [:maybe pos-int?]]
    [:max-string {:optional true} [:maybe pos-int?]]
    [:max-lines {:optional true} [:maybe pos-int?]]
    [:max-chars {:optional true} [:maybe pos-int?]]
    [:realize {:optional true} [:enum :never :shown :all]]]
   ```"
  [:map
   [:args? {:optional true} :boolean]
   [:output? {:optional true} :boolean]
   [:return? {:optional true} :boolean]
   [:limits {:optional true} [:or
                              LimitsOverride
                              [:map
                               [:args {:optional true} LimitsOverride]
                               [:output {:optional true} LimitsOverride]
                               [:return {:optional true} LimitsOverride]]]]])

(def PathOptions
  "bucket.spouts/path's options:
   - :dir         the directory (default \".\")
   - :name        the base of the file name (default the bucket's :name, else :id)
   - :timestamp?  start the file name with a timestamp (default true)

   Type:
   ```clojure
   [:map
    [:dir {:optional true} :string]
    [:name {:optional true} :string]
    [:timestamp? {:optional true} :boolean]]
   ```"
  [:map
   [:dir {:optional true} :string]
   [:name {:optional true} :string]
   [:timestamp? {:optional true} :boolean]])

(def PathFn
  "A path function, where spill writes a part of a bucket: called with the
   :bucket, the :part (:logs, :value, ...), the file's :ext and the :time
   of the spill, returns the file's path. bucket.spouts/path makes one.

   Type:
   ```clojure
   [:=> [:cat [:map
               [:bucket Bucket]
               [:part :keyword]
               [:ext :string]
               [:time inst?]]]
    :string]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
  [:=> [:cat [:map
              [:bucket Bucket]
              [:part :keyword]
              [:ext :string]
              [:time inst?]]]
   :string])

(def ThrowWhen
  "When bucket.spouts/throw-when's throw function throws: :never (the
   standard), :error (the bucket has errors), :nil (its value is nil),
   :error-or-nil (either).

   Type:
   ```clojure
   [:enum :never :error :nil :error-or-nil]
   ```"
  [:enum :never :error :nil :error-or-nil])

(def ThrowFn
  "A throw function, what spill does last: called with the bucket once
   everything is printed, it throws to stop the caller, or returns (anything)
   so spill gives the value. bucket.spouts/throw-when makes one.

   Type:
   ```clojure
   [:=> [:cat Bucket] :any]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
  [:=> [:cat Bucket] :any])

(def Destination
  "Where spill sends parts of a bucket, :stdout or :file: a vector of the
   parts (:id, :name, :logs, :meta, :errors, :value, any other key of the
   bucket, :bucket for all of it, :traces), or a map:
   - :parts   the parts
   - :format  how logs and errors are written (Format)
   - :path    for :file, where each part goes (PathFn)

   Type:
   ```clojure
   [:or
    [:sequential :keyword]
    [:map
     [:parts {:optional true} [:sequential :keyword]]
     [:format {:optional true} Format]
     [:path {:optional true} PathFn]]]

   ;; Format
   [:enum :text :json-lines :ecs :otel]

   ;; PathFn
   [:=> [:cat [:map
               [:bucket Bucket]
               [:part :keyword]
               [:ext :string]
               [:time inst?]]]
    :string]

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
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
  [:or
   [:sequential :keyword]
   [:map
    [:parts {:optional true} [:sequential :keyword]]
    [:format {:optional true} Format]
    [:path {:optional true} PathFn]]])

(def SpillOptions
  "bucket.spouts/spill's options, after the bucket:
   - :stdout         what is printed (Destination, default its logs, errors
                     and value as text)
   - :file           what is written to files (Destination, default none)
   - :log-fn         what of the logs is shown (LogFn)
   - :error-fn       what of the errors is shown (ErrorFn)
   - :error-exit     when the bucket failed, end the process with this
                     status (ExitStatus); nil (the default) keeps running
   - :throw-fn       what is done last, with the bucket printed (ThrowFn,
                     default (bucket.spouts/throw-when): never throws)

   Type:
   ```clojure
   [:map
    [:stdout {:optional true} Destination]
    [:file {:optional true} Destination]
    [:log-fn {:optional true} [:maybe LogFn]]
    [:error-fn {:optional true} [:maybe ErrorFn]]
    [:error-exit {:optional true} [:maybe ExitStatus]]
    [:throw-fn {:optional true} [:maybe ThrowFn]]]

   ;; Destination
   [:or
    [:sequential :keyword]
    [:map
     [:parts {:optional true} [:sequential :keyword]]
     [:format {:optional true} Format]
     [:path {:optional true} PathFn]]]

   ;; LogFn
   [:=> [:cat [:sequential LogEntry]] [:sequential LogEntry]]

   ;; ErrorFn
   [:=> [:cat Errors] [:sequential ErrorValue]]

   ;; ExitStatus
   [:int {:min 0 :max 255}]

   ;; ThrowFn
   [:=> [:cat Bucket] :any]

   ;; Format
   [:enum :text :json-lines :ecs :otel]

   ;; PathFn
   [:=> [:cat [:map
               [:bucket Bucket]
               [:part :keyword]
               [:ext :string]
               [:time inst?]]]
    :string]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

   ;; Errors
   [:vector ErrorEntry]

   ;; ErrorValue
   :any

   ;; Bucket
   [:map
    [:id Id]
    [:name {:optional true} :string]
    [:meta Meta]
    [:value :any]
    [:logs Logs]
    [:errors Errors]]

   ;; Time
   [:or int? inst?]

   ;; Level
   [:enum :debug :info :warning :error :critical]

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

   ;; CallMarker
   [:map
    [:event [:enum :enter :exit]]
    [:fn :string]
    [:error {:optional true} :string]]

   ;; Id
   :string

   ;; ErrorEntry
   [:map
    [:kind ErrorKind]
    [:message {:optional true} [:maybe :string]]
    [:exception {:optional true} Thrown]
    [:data {:optional true} :any]
    [:bucket {:optional true} Id]]

   ;; Meta
   :map

   ;; Logs
   [:vector LogEntry]

   ;; ErrorKind
   [:enum :reported :thrown :invalid :misuse]

   ;; Thrown
   [:fn {:error/message \"should be a Throwable\"} throwable?]
   ```"
  [:map
   [:stdout {:optional true} Destination]
   [:file {:optional true} Destination]
   [:log-fn {:optional true} [:maybe LogFn]]
   [:error-fn {:optional true} [:maybe ErrorFn]]
   [:error-exit {:optional true} [:maybe ExitStatus]]
   [:throw-fn {:optional true} [:maybe ThrowFn]]])

(def PourType
  "How pour-in combines the two values, from's (older) and to's (newer):
   - :auto     by type: maps merged, sets and sequences joined, a function
               called with to's value (the default)
   - :stir-in  from's value, a function, called with to's
   - :gather   both, [from to]
   - :drop     to's alone
   - a function of from's value and to's

   Type:
   ```clojure
   [:or
    [:enum :auto :stir-in :gather :drop]
    [:=> [:cat :any :any] :any]]
   ```"
  [:or
   [:enum :auto :stir-in :gather :drop]
   [:=> [:cat :any :any] :any]])

(def PourInOptions
  "bucket.spouts/pour-in's options, after the two buckets:
   - :name       the result's name (default to's)
   - :type       how the values combine (PourType, default :auto)
   - :meta-fn    how from's meta and to's combine (MetaFn)
   - :snapshot?  keep from's meta apart, under :previous-buckets (default
                 false); not with :meta-fn
   - :logs-fn    how the logs combine (LogsFn)
   - :errors-fn  how the errors combine (ErrorsFn)

   Type:
   ```clojure
   [:map
    [:name {:optional true} [:maybe :string]]
    [:type {:optional true} PourType]
    [:meta-fn {:optional true} MetaFn]
    [:snapshot? {:optional true} :boolean]
    [:logs-fn {:optional true} LogsFn]
    [:errors-fn {:optional true} ErrorsFn]]

   ;; PourType
   [:or
    [:enum :auto :stir-in :gather :drop]
    [:=> [:cat :any :any] :any]]

   ;; MetaFn
   [:=> [:cat [:* Meta]] [:maybe Meta]]

   ;; LogsFn
   [:=> [:cat [:* Logs]] [:maybe [:sequential LogEntry]]]

   ;; ErrorsFn
   [:=> [:cat [:* Errors]] [:maybe [:sequential ErrorEntry]]]

   ;; Meta
   :map

   ;; Logs
   [:vector LogEntry]

   ;; LogEntry
   [:map
    [:depth nat-int?]
    [:time Time]
    [:level Level]
    [:value :any]
    [:kind {:optional true} RecordedKind]
    [:fn {:optional true} [:maybe :string]]
    [:call {:optional true} CallMarker]
    [:bucket {:optional true} Id]]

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

   ;; RecordedKind
   [:enum :enter :args :output :return :exit :skip]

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
   [:name {:optional true} [:maybe :string]]
   [:type {:optional true} PourType]
   [:meta-fn {:optional true} MetaFn]
   [:snapshot? {:optional true} :boolean]
   [:logs-fn {:optional true} LogsFn]
   [:errors-fn {:optional true} ErrorsFn]])

(def SerializeOptions
  "bucket.spouts.extra/serialize-bucket's options, after the bucket:
   - :format      :edn (the default) or :json
   - :out         where it goes (OutputMode, default :both)
   - :dir         the directory of the file
   - :name        the base of the file name
   - :timestamp?  start the file name with a timestamp (default true)

   Type:
   ```clojure
   [:map
    [:format {:optional true} [:enum :edn :json]]
    [:out {:optional true} OutputMode]
    [:dir {:optional true} :string]
    [:name {:optional true} [:maybe :string]]
    [:timestamp? {:optional true} :boolean]]

   ;; OutputMode
   [:enum :both :stdout :file :none]
   ```"
  [:map
   [:format {:optional true} [:enum :edn :json]]
   [:out {:optional true} OutputMode]
   [:dir {:optional true} :string]
   [:name {:optional true} [:maybe :string]]
   [:timestamp? {:optional true} :boolean]])
