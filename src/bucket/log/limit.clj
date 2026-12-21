(ns bucket.log.limit
  "Size limits for values written into logs (the args: and returning: lines of
   wrap and fill).

   A value is cut down before it is printed, so huge or infinite values stay
   cheap to log:
   - :max-items   elements shown per collection; the rest becomes ...+N (or
                  ... when the size is unknown, e.g. a lazy or infinite seq)
   - :max-depth   nesting shown; deeper collections become #
   - :max-string  characters shown per string; the rest becomes ...+N chars
   - :max-lines   lines of a multi-line (pretty-printed) entry; the rest
                  becomes ...+N lines
   - :max-chars   characters of the whole printed entry

   Lazy sequences, per :realize:
   - :never  (default) nothing is realized: only the part that already exists
             is shown, then <unrealized> (or <lazy, unrealized> when none of it
             exists). Logging never runs your code.
   - :shown  realize as much as is shown (up to :max-items per sequence)
   - :all    realize the whole value first (hangs on an infinite sequence)
   Values are realized when they are recorded (see `kept`), with the :realize
   of `*limits*`; wrap does it inside its error catcher, so an exception
   thrown while realizing becomes a bucket error. Reference types (future,
   promise, delay) are never forced; they print their state. Per-value
   :realize is unreliable for lazy seqs: attaching metadata to one
   (with-limits) realizes its first chunk. Bind `*limits*` instead.

   A limit set to nil is off. Limits come from, in increasing priority:
   1. `*limits*` (defaults below; bind or alter-var-root it to change them)
   2. the log function's, when the logs are printed (bucket.log/limited, or
      the :limits of bucket.log/standard)
   3. metadata on a value: (with-limits v {...}) or (unlimited v), which
      applies to that value and everything inside it
   At levels 2 and 3, a map overrides the given keys and `false` turns all
   size limits off (:realize is kept).

   Below the limits themselves are the four ways a value is cut down:
   `limit` (a copy within the limits), `render` (printed, lines and
   characters capped), `printable` and `kept`. How each kind of value is
   cut is one level down, in bucket.log.limit.cut; the copy `kept` makes,
   in bucket.log.limit.kept."
  (:require [bucket.types :refer [AnyFn Limits LimitsOverride]]
            [bucket.opts :as opts]
            [bucket.log.limit.cut :as cut]
            [bucket.log.limit.kept :as kept]
            [clojure.string :as str]))

(def default-limits
  "The limits `*limits*` starts with (see namespace doc)."
  {:max-items 25
   :max-depth 6
   :max-string 200
   :max-lines 40
   :max-chars 4000
   :realize :never})

(def ^:dynamic *limits*
  "Limits used when nothing more specific is given."
  default-limits)

(def limit-keys
  "Keys a limits map may contain."
  (set (keys default-limits)))

(def size-keys
  "The limit keys that bound size (all but :realize)."
  (disj limit-keys :realize))

(def realize-choices
  "Values of :realize (see namespace doc)."
  [:never :shown :all])

(defn check!
  "Throw unless a limits option is false or a map of limit keys to positive integers or nil."
  {:malli/schema [:=> [:cat :string :keyword :any] :any]}
  [op k v]
  (when-not (or (false? v) (map? v))
    (throw (ex-info (str op ": " k " must be a map of limits or false, got " (opts/shown-value v))
                    {:option k :value (opts/shown-value v)})))
  (when (map? v)
    (opts/check! (str op " " k) limit-keys v)
    (when (contains? v :realize)
      (opts/check-choice! (str op " " k) :realize realize-choices (:realize v)))
    (doseq [[lk lv] (dissoc v :realize)
            :when (not (or (nil? lv) (pos-int? lv)))]
      (throw (ex-info (str op ": " k " " lk " must be a positive integer or nil, got " (opts/shown-value lv))
                      {:option k :limit lk :value (opts/shown-value lv)}))))
  v)

(defn per-kind?
  "Are `limits` given per kind, as {:args {...} :return {...}}, each key one of `kinds`?"
  {:malli/schema [:=> [:cat [:sequential :keyword] :any] :boolean]}
  [kinds limits]
  (boolean (and (map? limits)
                (seq limits)
                (every? (set kinds) (keys limits)))))

(defn check-per-kind!
  "Throw unless `options`' :limits, when given, are limits, or limits per kind (one of `kinds` each)."
  {:malli/schema [:=> [:cat :string [:sequential :keyword] :map] :nil]}
  [fn-name kinds options]
  (let [limits (:limits options)]
    (if (per-kind? kinds limits)
      (doseq [[kind kind-limits] limits]
        (check! fn-name kind kind-limits))
      (when (contains? options :limits)
        (check! fn-name :limits limits)))
    nil))

(defn for-kind
  "The limits `limits` set for entries of `kind`: its own when given per kind (`kinds`), else all of them."
  {:malli/schema [:=> [:cat [:sequential :keyword] :any :keyword] :any]}
  [kinds limits kind]
  (if (per-kind? kinds limits)
    (get limits kind)
    limits))

(defn layer
  "`limits` with override `v` on top: nil no change, false no size limits, a map merged."
  {:malli/schema [:=> [:cat [:maybe Limits] [:maybe LimitsOverride]] [:maybe Limits]]}
  [limits v]
  (cond
    (nil? v) limits
    (false? v) (-> (zipmap size-keys (repeat nil))
                   (assoc :realize (:realize limits :never)))
    :else (merge limits v)))

(defn resolve-limits
  "Effective limits: `*limits*` with each override in `overrides` layered on."
  {:malli/schema [:=> [:cat [:* [:maybe LimitsOverride]]] Limits]}
  [& overrides]
  (reduce layer *limits* overrides))

(defn with-limits
  "Attach limits to a collection (anything that takes metadata): a map of
   overrides, or false for none. They apply to it and everything inside it."
  {:malli/schema [:=> [:cat :any LimitsOverride] :any]}
  [x limits]
  (vary-meta x assoc ::limits limits))

(defn unlimited
  "Mark a collection to be logged in full, however large."
  {:malli/schema [:=> [:cat :any] :any]}
  [x]
  (with-limits x false))

(defn limit
  "A copy of `x` cut down to `limits`, realizing lazy seqs only as :realize allows."
  {:malli/schema [:function
                 [:=> [:cat :any] :any]
                 [:=> [:cat :any [:maybe Limits]] :any]
                 [:=> [:cat :any [:maybe Limits] nat-int?] :any]]}
  ([x] (limit x (resolve-limits)))
  ([x limits] (limit x limits 0))
  ([x limits depth]
   (let [limits (cut/own-limits layer x limits)
         sub (fn [child] (limit child limits (inc depth)))]
     (cond
       (nil? limits) x
       (string? x) (cut/limit-string x limits)
       (tagged-literal? x) (cut/limit-tagged x (fn [form] (limit form limits depth)))
       (not (cut/collection? x)) x
       (cut/too-deep? depth limits) cut/depth-marker
       (record? x) (cut/limit-record x sub)   ; before map?: records are maps
       (map? x) (cut/limit-map x sub limits)
       (set? x) (cut/limit-set x sub limits)
       (vector? x) (cut/limit-vector x sub limits)
       (cut/keep-unrealized? x limits) (cut/limit-realized-part x sub limits)
       :else (cut/limit-seq x sub limits)))))

(defn- entry-limits
  "The limits for the whole printed entry: `limits` with `x`'s own on top."
  {:malli/schema [:=> [:cat :any [:maybe Limits]] [:maybe Limits]]}
  [x limits]
  (when limits
    (cut/own-limits layer x limits)))

(defn render
  "`x` printed for a log entry within `limits` (nil: none): cut down,
   `prepare`d, printed with `print-fn`, then lines and characters capped."
  {:malli/schema [:=> [:cat :any [:maybe Limits] AnyFn AnyFn] :string]}
  [x limits prepare print-fn]
  (when (= :all (:realize limits)) (cut/realize-all x))
  (let [whole (entry-limits x limits)
        lines (-> (cond-> x
                    limits (limit limits))
                  prepare
                  print-fn
                  str/split-lines
                  vec
                  (cut/cap-lines (:max-lines whole)))]
    (-> (str/join "\n" lines)
        (cut/cap-chars (:max-chars whole)))))

(defn printable
  "`x` for a full printout (spill): no size limits, lazy seqs realized only as `*limits*` allows."
  {:malli/schema [:=> [:cat :any] :any]}
  [x]
  (limit x (layer *limits* false)))

(defn kept
  "A copy of `x` for a log entry to keep: uncut, lazy seqs realized as
   `limits`'s :realize allows. May throw while realizing."
  {:malli/schema [:=> [:cat :any [:maybe Limits]] :any]}
  [x limits]
  (when (= :all (:realize limits)) (cut/realize-all x))
  (kept/kept-copy x limits))
