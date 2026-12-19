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
   size limits off (:realize is kept)."
  (:require [bucket.opts :as opts]
            [bucket.log.secret :as secret]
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
  "Validate a limits option value: a map of limit keys to positive integers or
   nil, or false."
  [op k v]
  (when-not (or (false? v) (map? v))
    (throw (ex-info (str op ": " k " must be a map of limits or false, got " (pr-str v))
                    {:option k :value v})))
  (when (map? v)
    (opts/check! (str op " " k) limit-keys v)
    (when (contains? v :realize)
      (opts/check-choice! (str op " " k) :realize realize-choices (:realize v)))
    (doseq [[lk lv] (dissoc v :realize)
            :when (not (or (nil? lv) (pos-int? lv)))]
      (throw (ex-info (str op ": " k " " lk " must be a positive integer or nil, got " (pr-str lv))
                      {:option k :limit lk :value lv}))))
  v)

(defn layer
  "Apply one override `v` (nil: no change, false: no size limits, map: merged)
   on top of `limits` (nil means no limits at all)."
  [limits v]
  (cond
    (nil? v) limits
    (false? v) (-> (zipmap size-keys (repeat nil))
                   (assoc :realize (:realize limits :never)))
    :else (merge limits v)))

(defn resolve-limits
  "Effective limits: `*limits*` with each override in `overrides` layered on."
  [& overrides]
  (reduce layer *limits* overrides))

(defn with-limits
  "Attach limits to a collection (anything that takes metadata): a map of
   overrides, or false for none. They apply to it and everything inside it."
  [x limits]
  (vary-meta x assoc ::limits limits))

(defn unlimited
  "Mark a collection to be logged in full, however large."
  [x]
  (with-limits x false))

(defn- own-limits [x limits]
  (if-let [entry (when (instance? clojure.lang.IMeta x)
                   (-> x
                       meta
                       (find ::limits)))]
    (layer limits (val entry))
    limits))

(def ^:private depth-marker
  "Printed in place of a collection nested deeper than :max-depth."
  (symbol "#"))

(defn- marker [x n]
  (if (counted? x)
    (symbol (str "...+" (- (count x) n)))
    '...))

(defn- truncate-string [s n]
  (if (and n (> (count s) n))
    (str (subs s 0 n) "...+" (- (count s) n) " chars")
    s))

(defn- shown
  "[items-to-show more-marker-or-nil] for collection `x`."
  [x n]
  (if (nil? n)
    [(seq x) nil]
    (let [items (take (inc n) x)]
      (if (> (count items) n)
        [(take n items) (marker x n)]
        [items nil]))))

(def ^:private unrealized (symbol "<unrealized>"))
(def ^:private unrealized-whole (symbol "<lazy, unrealized>"))

(defn- pending? [x]
  (and (instance? clojure.lang.IPending x) (not (realized? x))))

(defn- shown-realized
  "Like `shown`, but walks sequence `x` only as far as it is already realized.
   Returns [items marker-or-nil], or nil when nothing of `x` is realized."
  [x n]
  (when-not (pending? x)
    (loop [remaining x
           items []]
      (let [remaining-items (when-not (pending? remaining) (seq remaining))]
        (cond
          (pending? remaining) [items unrealized]
          (nil? remaining-items) [items nil]
          (and n (= n (count items))) [items (marker x n)]
          :else (recur (rest remaining-items) (conj items (first remaining-items))))))))

(defn realize-all
  "Realize every lazy sequence in `x`, at any depth, and return `x`. Reference
   types (future, promise, delay, atom) are left alone. Never returns for an
   infinite sequence."
  [x]
  (cond
    (instance? clojure.lang.IDeref x) x
    (map? x) (do (doseq [[k v] x] (realize-all k) (realize-all v)) x)
    (or (coll? x) (seq? x)) (do (doseq [e x] (realize-all e)) x)
    :else x))

(defn- collection?
  "Seqs count as collections here: a lazy seq is cut down like a list."
  [x]
  (or (coll? x) (seq? x)))

(defn- too-deep?
  "Is a collection at `depth` past :max-depth?"
  [depth {:keys [max-depth]}]
  (and max-depth (>= depth max-depth)))

(defn- keep-unrealized?
  "Should seq `x` be shown only as far as it is already realized (:realize
   :never, the default)?"
  [x {:keys [realize]}]
  (and (seq? x) (= :never (or realize :never))))

(defn- with-marker
  "`items` with the more-marker appended when there is one."
  [items more]
  (cond-> items
    more (conj more)))

(defn- map-marker-entry
  "The more-marker of a map as one last entry: ...+3 becomes '... +3."
  [more]
  ['... (-> more
            str
            (subs 3)
            symbol)])

;; Each limit-* function cuts down one kind of value; `sub` limits a child
;; (one level deeper) with the same limits.

(defn- limit-string [s {:keys [max-string]}]
  ;; hide revealed secrets before cutting, so no prefix of one survives
  (let [scrubbed (secret/scrub-value s)]
    (if (string? scrubbed)
      (truncate-string scrubbed max-string)
      scrubbed)))

(defn- limit-record
  "Records keep every field (their keys are fixed); only the values are cut."
  [record sub]
  (reduce-kv (fn [limited k v] (assoc limited k (sub v))) record record))

(defn- limit-map
  "Built in one step so the entries, and the marker, keep their order."
  [m sub {:keys [max-items]}]
  (let [[items more] (shown m max-items)
        kvs (->> items
                 (mapcat (fn [[k v]] [(sub k) (sub v)]))
                 vec)]
    (->> (cond-> kvs
           more (into (map-marker-entry more)))
         (apply array-map))))

(defn- limit-set [s sub {:keys [max-items]}]
  (let [[items more] (shown s max-items)]
    (-> (->> items
             (map sub)
             set)
        (with-marker more))))

(defn- limit-vector [v sub {:keys [max-items]}]
  (let [[items more] (shown v max-items)]
    (-> (mapv sub items)
        (with-marker more))))

(defn- limit-seq
  "Any other seq, realized as far as :max-items needs."
  [xs sub {:keys [max-items]}]
  (let [[items more] (shown xs max-items)]
    (->> (with-marker (mapv sub items) more)
         (apply list))))

(defn- limit-realized-part
  "A lazy seq shown only as far as it is already realized; <lazy, unrealized>
   when none of it is."
  [xs sub {:keys [max-items]}]
  (if-let [[items more] (shown-realized xs max-items)]
    (->> (with-marker (mapv sub items) more)
         (apply list))
    unrealized-whole))

(defn- limit-tagged
  "A tagged literal (#atom {:n 1}, see bucket.wrap.recorder/snapshot) with its
   form cut down by `limit-form`, at the same depth: the tag prints in front of it."
  [x limit-form]
  (tagged-literal (:tag x) (limit-form (:form x))))

(defn limit
  "Return a copy of `x` cut down to `limits` (see namespace doc), ready to be
   printed. Lazy sequences are realized only as :realize allows."
  ([x] (limit x (resolve-limits)))
  ([x limits] (limit x limits 0))
  ([x limits depth]
   (let [limits (own-limits x limits)
         sub (fn [child] (limit child limits (inc depth)))]
     (cond
       (nil? limits) x
       (string? x) (limit-string x limits)
       (tagged-literal? x) (limit-tagged x (fn [form] (limit form limits depth)))
       (not (collection? x)) x
       (too-deep? depth limits) depth-marker
       (record? x) (limit-record x sub)   ; before map?: records are maps
       (map? x) (limit-map x sub limits)
       (set? x) (limit-set x sub limits)
       (vector? x) (limit-vector x sub limits)
       (keep-unrealized? x limits) (limit-realized-part x sub limits)
       :else (limit-seq x sub limits)))))

(defn cap-lines
  "Keep the first `max-lines` of `lines` (a vector of strings), replacing the
   rest with a \"...+N lines\" line."
  [lines max-lines]
  (if (and max-lines (> (count lines) max-lines))
    (-> lines
        (subvec 0 max-lines)
        (conj (str "...+" (- (count lines) max-lines) " lines")))
    lines))

(defn cap-chars
  "Cut printed text `s` to `max-chars` characters."
  [s max-chars]
  (if (and max-chars (> (count s) max-chars))
    (str (subs s 0 max-chars) "...+" (- (count s) max-chars) " chars")
    s))

(defn- entry-limits
  "The limits for the printed entry as a whole (its :max-lines and
   :max-chars): `limits`, with `x`'s own (with-limits, unlimited) on top,
   since they apply to x and everything inside it. nil stays nil (none)."
  [x limits]
  (when limits
    (own-limits x limits)))

(defn render
  "Print `x` for a log entry within `limits` (nil: none): realize it fully if
   :realize is :all, cut it down, apply `prepare` (e.g. secret redaction) to
   the cut-down copy, print it with `print-fn` (value -> string), then cap
   lines and characters, with x's own limits on top for those too. May
   throw while realizing (see :realize)."
  [x limits prepare print-fn]
  (when (= :all (:realize limits)) (realize-all x))
  (let [whole (entry-limits x limits)
        lines (-> (cond-> x
                    limits (limit limits))
                  prepare
                  print-fn
                  str/split-lines
                  vec
                  (cap-lines (:max-lines whole)))]
    (-> (str/join "\n" lines)
        (cap-chars (:max-chars whole)))))

(defn printable
  "`x` ready for a full printout (spill's bucket and meta output): no size
   limits, but lazy sequences are realized only as `*limits*`'s :realize
   allows (by default not at all)."
  [x]
  (limit x (layer *limits* false)))

;;; what a log entry keeps of a value: cut down only when printed

(defn- keep-meta
  "`copy` with the metadata of `x`, so x's own limits (with-limits, unlimited)
   still apply when the copy is printed."
  [x copy]
  (if (instance? clojure.lang.IObj copy)
    (with-meta copy (meta x))
    copy))

(defn- kept-seq
  "The part of sequence `xs` a log entry keeps, per :realize (see `kept`)."
  [xs sub {:keys [realize max-items]}]
  (case (or realize :never)
    :never (limit-realized-part xs sub {:max-items nil})
    :shown (limit-seq xs sub {:max-items max-items})
    :all (limit-seq xs sub {:max-items nil})))

(defn- kept-copy
  "`x` copied as `kept` says, collections rebuilt with their metadata."
  [x limits]
  (let [sub (fn [child] (kept-copy child limits))]
    (cond
      (map-entry? x) (clojure.lang.MapEntry. (sub (key x)) (sub (val x)))
      (record? x) (limit-record x sub)
      (map? x) (into (empty x) (map (fn [[k v]] [(sub k) (sub v)])) x)
      (or (vector? x) (set? x)) (into (empty x) (map sub) x)
      (seq? x) (keep-meta x (kept-seq x sub limits))
      :else x)))

(defn kept
  "A copy of `x` for a log entry to keep, cut down only when it is printed: no
   size limits, and every collection keeps its own limits (metadata). Lazy
   sequences are realized only as `limits`'s :realize allows: :never keeps the
   part that exists, :shown realizes up to :max-items of each, :all realizes
   everything (and hangs on an infinite sequence). May throw while realizing."
  [x limits]
  (when (= :all (:realize limits)) (realize-all x))
  (kept-copy x limits))
