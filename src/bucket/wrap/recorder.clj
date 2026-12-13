(ns bucket.wrap.recorder
  "How wrap records one call: the options bucket.wrap gives
   monad.instrument/traced.

   traced reports the events of a call ([:enter name], [:args args],
   [:output line], [:return value], [:exit name]); `entry` turns each into a
   bucket log entry:

   --> f                       at the caller's depth
       args: [1]               the body, one level deeper
       printed output
       --> g                   wrapped calls made inside f nest here
       <-- g (f)
       returning: 2
   <-- f

   Arguments and return values are rendered within size limits
   (bucket.log.limit) and with secrets redacted (bucket.log.secret). `around`
   runs the call itself: marked arguments reach f unwrapped, and while f
   runs, nested wrapped calls start at the body's depth.

   Entries hold nesting levels (:depth), not spaces: printing turns each
   level into spaces (bucket.log/print's :spacing)."
  (:require [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.pprint :as pp]
            [clojure.string :as str]))

;;; rendering values

(def args-label "args: ")

(def return-label "returning: ")

(defn- redacting
  "A function redacting secrets in a value, with `secret-keys` flagged."
  [secret-keys]
  (fn [value] (secret/redact value secret-keys)))

(defn- pretty-text
  "`value` pretty-printed, without the trailing newline."
  [value]
  (-> value
      pp/pprint
      with-out-str
      str/trimr))

(defn- align-under-label
  "`text` with its continuation lines indented to line up after `label`."
  [label text]
  (let [pad (->> " "
                 (repeat (count label))
                 (apply str))]
    (->> text
         str/split-lines
         (str/join (str "\n" pad)))))

(defn- render-pretty
  "`value` as text for the line starting with `label`: pretty-printed within
   `limits` (a vector of limit overrides, see
   bucket.log.limit/resolve-limits), secrets redacted, continuation lines
   aligned after the label."
  [label value limits secret-keys]
  (let [text (limit/render value
                           (apply limit/resolve-limits limits)
                           (redacting secret-keys)
                           pretty-text)]
    (align-under-label label text)))

(defn render-args
  "The argument list `args` as text, as a vector: pretty-printed within
   `limits`, secrets redacted, continuation lines aligned after args:."
  [args limits secret-keys]
  (render-pretty args-label (vec args) limits secret-keys))

(defn render-return
  "The return value as text: pretty-printed within `limits`, secrets
   redacted, continuation lines aligned after returning:."
  [value limits secret-keys]
  (render-pretty return-label value limits secret-keys))

;;; the layout of one call

(defn layout
  "Where the lines of a call go, for a call bucket whose logs are `logs`:
   :call-depth for --> and <--, :body-depth for everything between, and
   :caller, the function the <-- line returns to (bucket.log.entry/*caller*).
   Without --> / <-- lines the body stays at the call's depth."
  [logs {:keys [log-function?]}]
  (let [call-depth (entry/next-depth logs)]
    {:call-depth call-depth
     :body-depth (if log-function? (inc call-depth) call-depth)
     :caller entry/*caller*}))

;;; events to log entries

(defn- enter-entry [{:keys [call-depth]} fname]
  {:value (str "--> " fname)
   :depth call-depth
   :call (entry/call-marker :enter fname)})

(defn- exit-entry [{:keys [call-depth caller]} fname failure]
  {:value (entry/exit-message fname caller false)
   :depth call-depth
   :call (entry/call-marker :exit fname (some-> failure
                                                error-entry/describe-all))})

(defn- body-entry
  "An entry in the call's body; `check-secrets?` redacts the whole line when
   it looks password-like."
  [{:keys [body-depth]} text check-secrets?]
  {:value text
   :depth body-depth
   :check-secrets? check-secrets?})

(defn- args-entry [place args {:keys [log-limits args-limits secret-keys check-secrets?]}]
  (body-entry place
              (str args-label (render-args args [log-limits args-limits] secret-keys))
              check-secrets?))

(defn- return-entry [place value {:keys [log-limits return-limits secret-keys check-secrets?]}]
  (body-entry place
              (str return-label (render-return value [log-limits return-limits] secret-keys))
              check-secrets?))

(defn- output-entry
  "A line the function printed. Printed output is never redacted as
   password-like: it is what the function wrote."
  [{:keys [body-depth]} line]
  {:value line
   :depth body-depth})

(defn entry
  "A function turning each event of the call into a log entry (options for
   bucket.log.entry/append), or nil for events the options leave out
   (:log-function?, :log-args?, :log-return?)."
  [place {:keys [log-function? log-args? log-return?] :as options}]
  (fn [[kind detail failure]]
    (case kind
      :enter  (when log-function? (enter-entry place detail))
      :args   (when log-args? (args-entry place detail options))
      :output (output-entry place detail)
      :return (when log-return? (return-entry place detail options))
      :exit   (when log-function? (exit-entry place detail failure)))))

;;; running the call

(defn- reveal-marked
  "Call (run args) with marked arguments unwrapped; while it runs the
   revealed strings are hidden from new log and error entries (see
   bucket.log.secret/*revealed*)."
  [run args]
  (let [[plain revealed] (secret/reveal-all (vec args))]
    (if (empty? revealed)
      (run args)
      (secret/with-revealed revealed (fn [] (run plain))))))

(defn around
  "How the call runs (traced's :around): with marked arguments unwrapped
   unless :unmark-args is :never, and, when --> / <-- lines are logged, with
   bucket.log.entry/*depth* and *caller* bound so wrapped calls made inside
   f nest under this one."
  [{:keys [body-depth]} fname {:keys [log-function? unmark-args]}]
  (let [call (if (= :never unmark-args)
               (fn [run args] (run args))
               reveal-marked)]
    (fn [run args]
      (if log-function?
        (binding [entry/*depth* body-depth
                  entry/*caller* fname]
          (call run args))
        (call run args)))))

(defn result
  "f's return value as a bucket (traced's :result): a bucket as it is, so its
   logs and errors are kept; anything else grabbed with `grab`."
  [grab value]
  (if (type/bucket? value)
    value
    (grab value)))

(def defaults
  "wrap's recording options, as bucket.wrap documents them."
  {:log-function? true
   :log-args? true
   :log-return? true
   :redirect-stdout? true
   :catch-error? true
   :check-secrets? true
   :secret-keys #{}
   :unmark-args :auto})
