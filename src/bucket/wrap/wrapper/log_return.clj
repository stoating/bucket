(ns bucket.wrap.wrapper.log-return
  "The log-return wrapper of wrap's pipeline: the returning: line."
  (:require [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.pprint :as pp]
            [clojure.string :as str]))

(def ^:private label "returning: ")

(defn- pretty
  "Pretty-print `value` within `limits`, redacting secrets, and indent
   continuation lines to line up after the label."
  [value limits secret-keys]
  (let [text (limit/render value limits
                           (fn [value] (secret/redact value secret-keys))
                           (fn [value] (-> value
                                           pp/pprint
                                           with-out-str
                                           str/trimr)))
        pad (->> " "
                 (repeat (count label))
                 (apply str))]
    (->> text
         str/split-lines
         (str/join (str "\n" pad)))))

(defn- append-return-line
  "`logs` with the returning: line appended at `indent`."
  [logs indent text check-secrets?]
  (log/log (vec logs) (str label text)
           :indent indent
           :check-secrets? check-secrets?
           :indent-next indent))

(defn log-return
  "Wrap a function to log its return value after execution, e.g.
   \"returning: {:total 3}\". Larger values are pretty-printed over several lines.

   Nothing is logged when the call failed (the errors say what happened). If
   logging the value throws (only possible when :realize makes it realize a
   lazy value), the call fails with that error.

   Args:
   - f: function (call-bucket -> Bucket)
   - :check-secrets? (optional keyword arg) if true, redact the whole entry when it
     looks password-like (default true)
   - :secret-keys (optional keyword arg) set of map keys whose values are always
     replaced with <redacted>, at any depth; combined with
     `bucket.log.secret/*secret-keys*` (default #{}). Marked values
     (`bucket.log.secret/mark`) always print as <redacted>.
   - :limits (optional keyword arg) overrides layered on
     `bucket.log.limit/*limits*` at call time (each a map, false, or nil); see
     bucket.log.limit

   Returns: wrapped function that delegates to f and logs its result."
  [f & {:keys [check-secrets? secret-keys limits]
        :or {check-secrets? true
             secret-keys #{}
             limits []}}]
  (let [wrapped (fn [bucket]
                  (let [indent (entry/next-indent (:logs bucket []))
                        response (f bucket)]
                    (if (type/failed? response)
                      response
                      (let [[text failure] (type/attempt
                                            (fn []
                                              (pretty (:value response)
                                                      (apply limit/resolve-limits limits)
                                                      secret-keys)))]
                        (if failure
                          (type/fail response failure)
                          (update response :logs append-return-line indent text check-secrets?))))))]
    (with-meta wrapped (meta f))))
