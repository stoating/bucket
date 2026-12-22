(ns bucket.log.shape.parts
  "The parts a log function is built from, each a log function of its own:
   choosing entries (`without`, `only`), the returning: line's note
   (`note-passed`), size limits (`limited`), and rendering (`render`,
   `indented`). bucket.log.shape's `standard` puts them together; the text
   of each line is made in bucket.log.line."
  (:require [bucket.types :refer [FilterCriteria keyword-options LimitsOverride LineFns LogFn RecordedKind]]
            [bucket.log.filter :as filter]
            [bucket.log.limit :as limit]
            [bucket.log.line :as line]
            [bucket.util.entries :as entries :refer [each]]
            [bucket.opts :as opts]))

(def kinds
  "The kinds of recorded entries."
  [:enter :args :output :return :exit :skip])

(defn without
  "A log function leaving out the entries of `kinds`: (without :args :return)."
  {:malli/schema [:=> [:cat [:* RecordedKind]] LogFn]}
  [& left-out]
  (entries/without "log/without" kinds (vec left-out)))

(defn only
  "bucket.log/only: keep the entries meeting every criterion."
  {:malli/schema [:=> [:cat (keyword-options FilterCriteria)] LogFn]}
  [& args]
  (let [criteria (opts/keyword-args "log/only" args)]
    (filter/check-criteria! "log/only" criteria)
    (fn [logs]
      (filter/keep-matching logs criteria))))

(def passing-note
  "What a returning: line shows when the call only hands up its last nested call's value."
  "(passing previous result)")

(def note-passed
  "bucket.log/note-passed: `passing-note` in place of handed-up values."
  (each (fn [entry]
          (if (and (= :return (:kind entry)) (:passed? entry))
            (assoc entry :note passing-note)
            entry))))

(def limited-kinds
  "The kinds whose values `limited` cuts down."
  [:args :return])

(defn limited
  "bucket.log/limited: cut args: and returning: values (or only `kind`'s) to `limits`."
  {:malli/schema [:function
                 [:=> [:cat LimitsOverride] LogFn]
                 [:=> [:cat [:maybe [:enum :args :return]] LimitsOverride] LogFn]]}
  ([limits] (limited nil limits))
  ([kind limits]
   (when kind (opts/check-choice! "log/limited" :kind limited-kinds kind))
   (limit/check! "log/limited" :limits limits)
   (let [cut? (if kind #{kind} (set limited-kinds))]
     (each (fn [entry]
             (if (cut? (:kind entry))
               (update entry :limits limit/layer limits)
               entry))))))

(defn rendered
  "Every entry's message as the text printed (bucket.log.line), the --> and <-- lines made by `line-fns`'
   :enter-fn and :exit-fn when given. Run it after the parts reading recorded data."
  {:malli/schema [:=> [:cat LineFns] LogFn]}
  [line-fns]
  (each (fn [entry]
          (assoc entry :value (line/line line-fns entry)))))

(def render
  "bucket.log/render: `rendered` with the standard --> and <-- lines."
  (rendered {}))

(defn check-spacing!
  "Throw unless `spacing`, given to `fn-name`, is a non-negative integer."
  {:malli/schema [:=> [:cat :string :any] :nil]}
  [fn-name spacing]
  (when-not (nat-int? spacing)
    (throw (ex-info (str fn-name ": :spacing must be a non-negative integer (spaces per nesting level), got "
                         (pr-str spacing))
                    {:option :spacing :value spacing}))))

(defn indented
  "bucket.log/indented: each entry's :indent, `spacing` spaces per :depth."
  {:malli/schema [:=> [:cat nat-int?] LogFn]}
  [spacing]
  (check-spacing! "log/indented" spacing)
  (each (fn [entry]
          (assoc entry :indent (* spacing (:depth entry 0))))))
