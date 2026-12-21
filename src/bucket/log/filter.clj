(ns bucket.log.filter
  "bucket.log/filter's criteria (level, depth, time, value): each takes the logs, a comparison and a target."
  (:refer-clojure :exclude [time])
  (:require [bucket.types :refer [FilterCriteria Level LogEntry Logs Regex Time]]
            [bucket.opts :as opts])
  (:import [java.time Instant]))

(defn- ->millis
  "An inst (Instant, Date) or a number of epoch millis as a long; nil for anything else."
  {:malli/schema [:=> [:cat :any] [:maybe :int]]}
  [t]
  (cond
    (inst? t) (inst-ms t)
    (number? t) (long t)
    :else nil))

(def ^:private level-order
  {:debug 0 :info 1 :warning 2 :error 3 :critical 4})

(defn- level-rank
  "Position of `level` from :debug to :critical; unknown levels rank as :debug."
  {:malli/schema [:=> [:cat :any] nat-int?]}
  [level]
  (level-order level 0))

(defn- compares?
  "Does `x` compare to `target` per `type` (:lte, :gte, :eq)?"
  {:malli/schema [:=> [:cat :keyword :any :any] :boolean]}
  [type x target]
  (case type
    :lte (<= x target)
    :gte (>= x target)
    :eq (= x target)
    false))

(defn- ->pattern
  {:malli/schema [:=> [:cat :any] Regex]}
  [value]
  (if (instance? java.util.regex.Pattern value)
    value
    (re-pattern (str value))))

(defn- matches?
  "Does `pattern` match `value` as text, (str value), so data matches by its printed form?"
  {:malli/schema [:=> [:cat Regex :any] :boolean]}
  [pattern value]
  (boolean (re-find pattern (str value))))

(defn level
  "Entries whose :level compares to `value` per `type`."
  {:malli/schema [:=> [:cat [:sequential LogEntry] :keyword Level] Logs]}
  [logs type value]
  (let [target (level-rank value)]
    (filterv (fn [entry] (compares? type (level-rank (:level entry)) target))
             logs)))

(defn depth
  "Entries whose :depth (default 0) compares to `value` per `type`."
  {:malli/schema [:=> [:cat [:sequential LogEntry] :keyword :any] Logs]}
  [logs type value]
  (let [target (if (number? value) value 0)]
    (filterv (fn [entry] (compares? type (or (:depth entry) 0) target))
             logs)))

(defn time
  "Entries whose :time compares to `value` (an inst or millis; nil is now) per `type`."
  {:malli/schema [:=> [:cat [:sequential LogEntry] :keyword [:maybe Time]] Logs]}
  [logs type value]
  (let [target (or (->millis value) (inst-ms (Instant/now)))]
    (filterv (fn [entry]
               (when-let [entry-ms (->millis (:time entry))]
                 (compares? type entry-ms target)))
             logs)))

(defn value
  "Entries whose :value, as text, matches (:eq) or doesn't match (:neq) regex `value`."
  {:malli/schema [:=> [:cat [:sequential LogEntry] :keyword [:or :string Regex]] Logs]}
  [logs type value]
  (let [pattern (->pattern value)]
    (filterv (fn [entry]
               (let [match? (matches? pattern (:value entry))]
                 (case type
                   :eq match?
                   :neq (not match?)
                   false)))
             logs)))

(def criteria
  "Each criterion's filter, comparisons and example."
  {:level {:keep level :comparisons [:lte :gte :eq] :example [:gte :warning]}
   :depth {:keep depth :comparisons [:lte :gte :eq] :example [:lte 1]}
   :time {:keep time :comparisons [:lte :gte :eq] :example [:gte 1700000000000]}
   :value {:keep value :comparisons [:eq :neq] :example [:neq #"heartbeat"]}})

(defn- comparison-pair?
  "Is `spec` a [comparison target] vector?"
  {:malli/schema [:=> [:cat :any] :boolean]}
  [spec]
  (and (vector? spec) (= 2 (count spec))))

(defn- not-a-pair-message
  "The error message for a criterion whose spec isn't [comparison target]."
  {:malli/schema [:=> [:cat :string :keyword :any] :string]}
  [fn-name criterion spec]
  (str fn-name ": " criterion " takes [comparison target], e.g. "
       criterion " " (pr-str (get-in criteria [criterion :example]))
       ", got " (opts/shown-values spec)))

(defn- target-problem
  "What is wrong with `target` for `criterion`, or nil."
  {:malli/schema [:=> [:cat :keyword :any] [:maybe :string]]}
  [criterion target]
  (case criterion
    :depth (when-not (nat-int? target)
             (str "must be a whole number, got " (opts/shown-value target)))
    :time (when-not (or (nil? target) (int? target) (inst? target))
            (str "must be epoch millis, an inst (an Instant, a java.util.Date), or nil for now, got "
                 (opts/shown-value target)))
    :value (cond
             (instance? java.util.regex.Pattern target) nil
             (not (string? target)) (str "must be a string or a regex, got " (opts/shown-value target))
             :else (let [compiled (try (re-pattern target)
                                       (catch java.util.regex.PatternSyntaxException e
                                         (str "is not a valid regex: " (.getDescription e))))]
                     (when (string? compiled) compiled)))
    nil))

(defn check-criterion!
  "Throw unless `spec` is a valid [comparison target] for `criterion`."
  {:malli/schema [:=> [:cat :string :keyword :any] :any]}
  [fn-name criterion spec]
  (when-not (comparison-pair? spec)
    (throw (ex-info (not-a-pair-message fn-name criterion spec)
                    {:fn fn-name :criterion criterion :value (opts/shown-values spec)})))
  (let [[comparison target] spec]
    (opts/check-choice! fn-name criterion (get-in criteria [criterion :comparisons]) comparison)
    (when (= :level criterion)
      (opts/check-choice! fn-name :level (keys level-order) target))
    (when-let [problem (target-problem criterion target)]
      (throw (ex-info (str fn-name ": the target of " criterion " " problem)
                      {:fn fn-name :criterion criterion :value (opts/shown-value target)}))))
  spec)

(defn check-criteria!
  "Throw unless `specs` holds only known, valid criteria."
  {:malli/schema [:=> [:cat :string :map] :map]}
  [fn-name specs]
  (opts/check! fn-name (set (keys criteria)) specs)
  (doseq [[criterion spec] specs]
    (check-criterion! fn-name criterion spec))
  specs)

(defn keep-matching
  "The entries of `logs` meeting every criterion in `specs`."
  {:malli/schema [:=> [:cat [:sequential LogEntry] FilterCriteria] Logs]}
  [logs specs]
  (reduce (fn [kept [criterion [comparison target]]]
            ((get-in criteria [criterion :keep]) kept comparison target))
          (vec logs)
          specs))
