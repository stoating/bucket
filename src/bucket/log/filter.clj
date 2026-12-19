(ns bucket.log.filter
  "Filtering log entries by level, depth, time or message. bucket.log/filter
   is the public front door: it takes criteria like {:level [:gte :warning]}
   (see `criteria`), checks them with `check-criterion!` and applies them with
   `keep-matching`. Each filter function here takes the log vector, a
   comparison and a target, and returns the kept entries as a vector."
  (:refer-clojure :exclude [time])
  (:require [bucket.opts :as opts])
  (:import [java.time Instant]))

(defn- ->millis
  "An Instant or a number of epoch millis as a long; nil for anything else."
  [t]
  (cond
    (instance? Instant t) (inst-ms t)
    (number? t) (long t)
    :else nil))

(def ^:private level-order
  {:debug 0 :info 1 :warning 2 :error 3 :critical 4})

(defn- level-rank
  "Position of `level` in :debug < :info < :warning < :error < :critical;
   unknown levels rank as :debug."
  [level]
  (level-order level 0))

(defn- compares?
  "Does `x` compare to `target` per `type` (:lte, :gte or :eq)? Any other
   type keeps nothing."
  [type x target]
  (case type
    :lte (<= x target)
    :gte (>= x target)
    :eq (= x target)
    false))

(defn- ->pattern [value]
  (if (instance? java.util.regex.Pattern value)
    value
    (re-pattern (str value))))

(defn- matches? [pattern text]
  (boolean (and text (re-find pattern text))))

(defn level
  "Entries whose :level compares to level `value` per `type` (:lte, :gte, :eq),
   in the order :debug < :info < :warning < :error < :critical. Unknown levels
   count as :debug."
  [logs type value]
  (let [target (level-rank value)]
    (filterv (fn [entry] (compares? type (level-rank (:level entry)) target))
             logs)))

(defn depth
  "Entries whose :depth (missing counts as 0) compares to `value` per `type`
   (:lte, :gte, :eq). A non-numeric `value` counts as 0."
  [logs type value]
  (let [target (if (number? value) value 0)]
    (filterv (fn [entry] (compares? type (or (:depth entry) 0) target))
             logs)))

(defn time
  "Entries whose :time compares to `value` (an Instant or epoch millis; nil
   means now) per `type` (:lte, :gte, :eq). Entries without a time are dropped."
  [logs type value]
  (let [target (or (->millis value) (inst-ms (Instant/now)))]
    (filterv (fn [entry]
               (when-let [entry-ms (->millis (:time entry))]
                 (compares? type entry-ms target)))
             logs)))

(defn value
  "Entries whose :value matches regex `value` (a Pattern, or a string turned
   into one) when `type` is :eq, or doesn't match when it is :neq."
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
  "The criteria bucket.log/filter takes: for each, the function that keeps
   matching entries, the comparisons it accepts and an example."
  {:level {:keep level :comparisons [:lte :gte :eq] :example [:gte :warning]}
   :depth {:keep depth :comparisons [:lte :gte :eq] :example [:lte 1]}
   :time {:keep time :comparisons [:lte :gte :eq] :example [:gte 1700000000000]}
   :value {:keep value :comparisons [:eq :neq] :example [:neq #"heartbeat"]}})

(defn- comparison-pair?
  "Is `spec` a [comparison target] vector?"
  [spec]
  (and (vector? spec) (= 2 (count spec))))

(defn- not-a-pair-message
  "The error message for a criterion whose spec isn't [comparison target]."
  [fn-name criterion spec]
  (str fn-name ": " criterion " takes [comparison target], e.g. "
       criterion " " (pr-str (get-in criteria [criterion :example]))
       ", got " (pr-str spec)))

(defn check-criterion!
  "Throw unless `spec` is a valid [comparison target] for `criterion`: a
   comparison it accepts and, for :level, a known level. Returns `spec`."
  [fn-name criterion spec]
  (when-not (comparison-pair? spec)
    (throw (ex-info (not-a-pair-message fn-name criterion spec)
                    {:fn fn-name :criterion criterion :value spec})))
  (let [[comparison target] spec]
    (opts/check-choice! fn-name criterion (get-in criteria [criterion :comparisons]) comparison)
    (when (= :level criterion)
      (opts/check-choice! fn-name :level (keys level-order) target)))
  spec)

(defn check-criteria!
  "Throw unless `specs` (a map of criterion to [comparison target]) holds only
   known criteria, each valid (see `check-criterion!`). Returns `specs`."
  [fn-name specs]
  (opts/check! fn-name (set (keys criteria)) specs)
  (doseq [[criterion spec] specs]
    (check-criterion! fn-name criterion spec))
  specs)

(defn keep-matching
  "The entries of `logs` that meet every criterion in `specs`, a map like
   {:level [:gte :info] :value [:neq #\"heartbeat\"]}. No criteria keep every entry."
  [logs specs]
  (reduce (fn [kept [criterion [comparison target]]]
            ((get-in criteria [criterion :keep]) kept comparison target))
          (vec logs)
          specs))
