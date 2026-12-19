(ns bucket.util.format
  "Text formatting: log lines, error lists, file names, and readable names for
   functions (`fn-name`)."
  (:require [clojure.pprint :as pp]
            [clojure.string :as str]
            [bucket.util.defaults :as default])
  (:import [java.time Instant]
           [java.time.format DateTimeFormatter]
           [java.time ZoneId]))

(def date-text
  "Formatter for the timestamp at the start of a printed log line, in the
   system time zone, e.g. \"Mon Jan 15 10:30:00 2024\"."
  (-> (DateTimeFormatter/ofPattern "EEE MMM dd HH:mm:ss yyyy")
      (.withZone (ZoneId/systemDefault))))

(defn log-text
  "A log entry as one printed line: its time, its level, then its message
   indented by its :indent spaces (bucket.log/indented), else
   bucket.util.defaults/spacing per nesting level (:depth). Continuation lines of a
   multi-line message line up under its start."
  [{:keys [depth time level value indent]}]
  (let [instant (if (instance? Long time)
                  (Instant/ofEpochMilli time)
                  time)
        timestamp (.format date-text instant)
        log-level (str/upper-case (name level))
        spaces (str/join (repeat (or indent (* (or depth 0) default/spacing)) " "))
        prefix (format "%s - %-8s:%s" timestamp log-level spaces)
        ;; continuation lines of a multi-line message line up under its start
        continuation (->> " "
                          (repeat (count prefix))
                          str/join
                          (str "\n"))]
    (->> (str/replace (str value) #"\r?\n" continuation)
         (str prefix))))

(def file-date
  "Formatter for timestamps in file names (yyMMddHHmmssSSS), in the system
   time zone."
  (-> (DateTimeFormatter/ofPattern "yyMMddHHmmssSSS")
      (.withZone (ZoneId/systemDefault))))

(defn pretty-text
  "`x` pretty-printed, as a string."
  [x]
  (with-out-str
    (pp/pprint x)))

(defn timestamp-text
  "The time `instant` as it starts a file name (see `file-date`)."
  [instant]
  (.format file-date instant))

(defn filename-timestamp
  "Generate a timestamp string for filenames using the standard format."
  []
  (timestamp-text (Instant/now)))

(defn filename
  "Generate a filename string using timestamp, name, and formatting options.

   Invocation styles:
   - Positional mode (odd arity): first argument is treated as the `:name`
     and the remaining args must be keyword pairs.
   - Keyword mode   (even arity): all arguments are interpreted as keyword
     pairs, allowing `:name` to be omitted entirely.

   Recognised keyword options:
   - :name        -> base filename without extension
   - :timestamp?  -> prepend timestamp when true (default false)
   - :type        -> fallback base name when no name/timestamp supplied (default \"file\")
   - :ext         -> file extension without dot (default \"txt\")"
  [& args]
  (let [kw-args (if (odd? (count args))
                  (apply hash-map :name (first args) (rest args))
                  (apply hash-map args))
        {:keys [name timestamp? type ext]
         :or {timestamp? false type "file" ext "txt"}} kw-args
        ts (when timestamp? (filename-timestamp))]
    (cond
      (and ts name) (str ts "-" name "." ext)
      ts (str ts "." ext)
      name (str name "." ext)
      :else (str type "." ext))))

(def ^:private java-method-piece
  ;; Clojure 1.12 compiles a method value like Math/abs or String/.toUpperCase
  ;; to a fn class named invoke__Math_abs or invoke__String__DOT_toUpperCase
  #"^invoke__([^_]+)_(_DOT_)?(.+)$")

(defn- java-method-name [piece]
  (when-let [[_ cls dot method] (re-matches java-method-piece piece)]
    (str cls "/" (when dot ".") (clojure.lang.Compiler/demunge method))))

(defn- generated-piece?
  "True for a class-name piece the compiler made up: eval123."
  [piece]
  (boolean (re-matches #"eval\d+" piece)))

(defn- class-pieces
  "`f`'s class name split at $: the namespace part (demunged when f is a
   Clojure fn) and the pieces after it, still munged, without the
   compiler's __456 suffixes and eval123 pieces. For my.ns$outer_fn$fn__12:
   [\"my.ns\" (\"outer_fn\" \"fn\")]."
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
  "ns/name for a fn whose class pieces (see `class-pieces`) are `pieces`:
   the innermost name, or <outer>/fn for an anonymous fn made inside the
   named function outer."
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
  [f]
  (let [[ns-part pieces] (class-pieces f)
        innermost (last pieces)]
    (cond
      (nil? innermost) ns-part
      (java-method-name innermost) (java-method-name innermost)
      :else (local-fn-name ns-part pieces))))

(defn- interpreted?
  "True for a function babashka interpreted: its class is the interpreter's
   (sci's), so its name can't be read from it."
  [f]
  (-> f
      class
      .getName
      (str/starts-with? "sci.")))

(defn- var-holding
  "The var, in any loaded namespace, whose value is `f`, or nil. (Babashka's
   own namespaces may intern things other than vars: those are skipped.)"
  [f]
  (->> (all-ns)
       (mapcat (fn [the-ns] (vals (ns-interns the-ns))))
       (filter (fn [the-var] (and (var? the-var)
                                  (bound? the-var)
                                  (identical? f @the-var))))
       first))

(defn- name-from-var
  "ns/name of the var holding `f` (see `var-holding`), or \"fn\" when no var
   holds it."
  [f]
  (if-let [the-var (var-holding f)]
    (let [{var-ns :ns var-name :name} (meta the-var)]
      (str (ns-name var-ns) "/" var-name))
    "fn"))

(defn fn-name
  "Readable name for `f`: its :name metadata, else a name rebuilt from the
   class the compiler generated for it:
   - a var's function: \"clojure.core/inc\", \"clojure.core//\"
   - a named local (letfn, (fn name [...]), a let-bound fn): \"my.ns/name\"
   - an anonymous fn: \"my.ns/fn\", or \"my.ns/outer/fn\" when made inside the
     named function outer, e.g. \"clojure.core/comp/fn\" for (comp f g)
   - a Java method value (Clojure 1.12): \"Math/abs\", \"String/.toUpperCase\",
     \"ArrayList/new\" (the package isn't recorded, so it isn't shown)
   The compiler's eval123 and __456 parts are dropped. Anything else (a
   keyword, a set, a Java object) is named by its class.

   In babashka, functions defined in your code are interpreted and have no
   class of their own: such a function is named after the var holding it
   (\"my.ns/name\"), and is \"fn\" when no var holds it (anonymous and local
   functions)."
  [f]
  (or (some-> f
              meta
              :name
              str)
      (if (interpreted? f)
        (name-from-var f)
        (name-from-class f))))
