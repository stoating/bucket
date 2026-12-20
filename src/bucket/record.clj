(ns bucket.record
  "Recording functions: what wrap and fill keep of each call. Give one as
   wrap's or fill's :record-fn; without one they record with `standard`.

   ```clojure
   (wrap {:record-fn (record/standard :return? false)} f x)
   (bucket/fill {:record-fn (record/standard :limits {:max-items 10})} job)
   ```

   Whatever is recorded is copied and redacted by bucket, so no recording
   function can keep a secret; --> and <-- are always recorded. What is
   printed of the record is the log function's choice (bucket.log)."
  (:require [bucket.types :refer [RecordFn RecordStandardOptions keyword-options]]
            [bucket.record.standard :as standard]))

(defn standard
  "The standard recording function: every argument list, printed line and
   returned value, whole.

   Options:
   - :args?, :output?, :return?  record that kind of entry (default true)
   - :limits  how much of each value to keep (see bucket.log.limit): a map
              of some of :max-items, :max-depth, :max-string (none by
              default) and :realize (default :never: lazy values are kept
              as far as they are realized; :shown or :all realize them, so
              their exceptions fail the call), for every kind or per kind,
              {:args {...} :return {...}}; false keeps them whole

   A recording function of your own takes one entry, {:kind :args|:output|:return
   :fn name :depth n :value the-value}, and returns the entry to record (its
   :value changed or not) or nil to leave it out."
  {:malli/schema [:=> [:cat (keyword-options RecordStandardOptions)] RecordFn]}
  [& options]
  (apply standard/standard options))
