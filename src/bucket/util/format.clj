(ns bucket.util.format
  "Text formatting: log lines, error lists, file names, and readable names for
   functions (`fn-name`)."
  (:require [bucket.types :refer [AnyFn LogEntry Time Var]]
            [clojure.pprint :as pp]
            [clojure.string :as str])
  (:import [java.time Instant]
           [java.time.format DateTimeFormatter]
           [java.time ZoneId]))

(def spacing
  "Spaces per nesting level (a log entry's :depth) in printed log lines."
  4)

(defn time->millis
  "A log entry's :time as epoch millis: any integer, or any inst (an Instant, a java.util.Date)."
  {:malli/schema [:=> [:cat Time] :int]}
  [time]
  (if (int? time) (long time) (inst-ms time)))

(defn time->instant
  "A log entry's :time as an Instant (see `time->millis`)."
  {:malli/schema [:=> [:cat Time] inst?]}
  [time]
  (if (instance? Instant time) time (Instant/ofEpochMilli (time->millis time))))

(def date-text
  "Formatter for a printed log line's time, in the system zone: \"Mon Jan 15 10:30:00 2024\"."
  (-> (DateTimeFormatter/ofPattern "EEE MMM dd HH:mm:ss yyyy")
      (.withZone (ZoneId/systemDefault))))

(declare pretty-text)

(defn log-text
  "A log entry as one printed line: time, level, indent, message (data pretty-printed); continuation lines
   aligned."
  {:malli/schema [:=> [:cat LogEntry] :string]}
  [{:keys [depth time level value indent]}]
  (let [timestamp (.format date-text (time->instant time))
        log-level (str/upper-case (name level))
        spaces (str/join (repeat (or indent (* (or depth 0) spacing)) " "))
        prefix (format "%s - %-8s:%s" timestamp log-level spaces)
        ;; continuation lines of a multi-line message line up under its start
        continuation (->> " "
                          (repeat (count prefix))
                          str/join
                          (str "\n"))]
    (->> (str/replace (if (coll? value) (str/trimr (pretty-text value)) (str value)) #"\r?\n" continuation)
         (str prefix))))

(def file-date
  "Formatter for timestamps in file names (yyMMddHHmmssSSS), in the system zone."
  (-> (DateTimeFormatter/ofPattern "yyMMddHHmmssSSS")
      (.withZone (ZoneId/systemDefault))))

(defn pretty-text
  "`x` pretty-printed, as a string."
  {:malli/schema [:=> [:cat :any] :string]}
  [x]
  (with-out-str
    (pp/pprint x)))

(defn timestamp-text
  "The time `instant` as it starts a file name (see `file-date`)."
  {:malli/schema [:=> [:cat inst?] :string]}
  [instant]
  (.format file-date instant))

(defn filename
  "A file name: <timestamp>-<name>.<ext>, the timestamp only when
   `timestamp?`, and `type` in place of a missing name (\"meta.edn\"), else
   \"bucket\"."
  {:malli/schema [:=> [:cat [:maybe :string] [:map
                                              [:timestamp? {:optional true} [:maybe :boolean]]
                                              [:type {:optional true} [:maybe :string]]
                                              [:ext :string]]]
                  :string]}
  [name {:keys [timestamp? type ext]}]
  (let [ts (when timestamp? (timestamp-text (Instant/now)))]
    (str (cond
           (and ts name) (str ts "-" name)
           ts ts
           name name
           :else (or type "bucket"))
         "." ext)))

(def ^:private java-method-piece
  ;; Clojure 1.12 compiles a method value like Math/abs or String/.toUpperCase
  ;; to a fn class named invoke__Math_abs or invoke__String__DOT_toUpperCase
  #"^invoke__([^_]+)_(_DOT_)?(.+)$")

(defn- java-method-name
  {:malli/schema [:=> [:cat :string] [:maybe :string]]}
  [piece]
  (when-let [[_ cls dot method] (re-matches java-method-piece piece)]
    (str cls "/" (when dot ".") (clojure.lang.Compiler/demunge method))))

(defn- generated-piece?
  "True for a class-name piece the compiler made up: eval123."
  {:malli/schema [:=> [:cat :string] :boolean]}
  [piece]
  (boolean (re-matches #"eval\d+" piece)))

(defn- class-pieces
  "`f`'s class name split at $, without the compiler's __456 and eval123:
   my.ns$outer_fn$fn__12 gives [\"my.ns\" (\"outer_fn\" \"fn\")]."
  {:malli/schema [:=> [:cat :any] [:tuple :string [:sequential :string]]]}
  [f]
  (let [[ns-raw & pieces] (-> f
                              class
                              .getName
                              (str/split #"\$"))
        ns-part (if (seq pieces) (clojure.lang.Compiler/demunge ns-raw) ns-raw)]
    [ns-part (->> pieces
                  (map (fn [piece] (str/replace piece #"__\d+$" "")))
                  (remove generated-piece?))]))

(defn- local-fn-name
  "ns/name from class `pieces`: the innermost name, or <outer>/fn for an anonymous fn."
  {:malli/schema [:=> [:cat :string [:sequential :string]] :string]}
  [ns-part pieces]
  (let [names (map (fn [piece] (clojure.lang.Compiler/demunge piece)) pieces)
        local (last names)
        outer (->> names
                   butlast
                   (remove #{"fn"})
                   last)]
    (str ns-part "/" (if (and (= "fn" local) outer)
                       (str outer "/fn")
                       local))))

(defn- name-from-class
  "A readable name for `f` rebuilt from its class name (see `fn-name`)."
  {:malli/schema [:=> [:cat :any] :string]}
  [f]
  (let [[ns-part pieces] (class-pieces f)
        innermost (last pieces)]
    (cond
      (nil? innermost) ns-part
      (java-method-name innermost) (java-method-name innermost)
      :else (local-fn-name ns-part pieces))))

(defn- interpreted?
  "True for a function babashka interpreted: its class is sci's, so it names nothing."
  {:malli/schema [:=> [:cat AnyFn] :boolean]}
  [f]
  (-> f
      class
      .getName
      (str/starts-with? "sci.")))

(defn- var-holding
  "The var whose value is `f`, or nil (skipping non-vars babashka interns)."
  {:malli/schema [:=> [:cat AnyFn] [:maybe Var]]}
  [f]
  (->> (all-ns)
       (mapcat (fn [the-ns] (vals (ns-interns the-ns))))
       (filter (fn [the-var] (and (var? the-var)
                                  (bound? the-var)
                                  (identical? f @the-var))))
       first))

(defn- name-from-var
  "ns/name of the var holding `f`, or \"fn\"."
  {:malli/schema [:=> [:cat AnyFn] :string]}
  [f]
  (if-let [the-var (var-holding f)]
    (let [{var-ns :ns var-name :name} (meta the-var)]
      (str (ns-name var-ns) "/" var-name))
    "fn"))

(defn fn-name
  "A readable name for `f`: its :name metadata, else rebuilt from its class
   (\"clojure.core/inc\", \"my.ns/outer/fn\", \"Math/abs\"), else from the var
   holding it (babashka), else its class."
  {:malli/schema [:=> [:cat AnyFn] :string]}
  [f]
  (or (some-> f
              meta
              :name
              str)
      (if (interpreted? f)
        (name-from-var f)
        (name-from-class f))))
