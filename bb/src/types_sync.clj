(ns types-sync
  "Keeps what is made from bucket's types in step with them. The types are
   written once, as the defs of bucket.types and the {:malli/schema ...} of
   each function; from them come:
   - the end of each type's docstring: a Type: line, then its schema as
     written, then every type it uses, all the way down, so an editor's
     hover over a type's name shows the whole type;
   - clj-kondo's type config (resources/clj-kondo.exports/...), so an editor
     warns about a call that breaks a function's type as you type it.
   bb types:sync writes both; bb types:check fails when either is stale."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]
            [rewrite-clj.zip :as z]))

(def types-file "src/bucket/types.clj")

(def kondo-file "resources/clj-kondo.exports/io.github.stoating/bucket/config.edn")

(def marker
  "The line a type's generated docstring part starts with: everything after it is rewritten."
  "Type:")

(defn dedent
  "`text` of a form that started at column `col` (1-based): its later lines moved left as far."
  [text col]
  (let [[first-line & more] (str/split-lines text)
        prefix (apply str (repeat (dec col) " "))]
    (->> more
         (map (fn [line] (if (str/starts-with? line prefix) (subs line (count prefix)) (str/triml line))))
         (cons first-line)
         (str/join "\n"))))

(defn- form-text [zloc]
  (dedent (z/string zloc) (second (z/position zloc))))

(defn- symbols-in [zloc]
  (->> (tree-seq n/inner? n/children (z/node zloc))
       (filter (fn [node] (and (= :token (n/tag node)) (symbol? (n/sexpr node)))))
       (map n/sexpr)))

(defn- type-name? [sym]
  (and (simple-symbol? sym) (Character/isUpperCase (char (first (name sym))))))

(defn- parse [text]
  (z/of-string text {:track-position? true}))

(defn- type-def
  "The parts of `form` when it defines a type, (def Name \"doc\" schema), else nil."
  [form]
  (let [[head-loc name-loc doc-loc value-loc] (->> (some-> form z/down) (iterate z/right) (take-while some?))]
    (when (and (= :list (z/tag form))
               (= 'def (some-> head-loc z/sexpr))
               (type-name? (some-> name-loc z/sexpr))
               (string? (some-> doc-loc z/sexpr))
               value-loc)
      {:sym (z/sexpr name-loc) :doc-loc doc-loc :value-loc value-loc})))

(defn types-of
  "From the text of bucket.types: {Name {:text schema-text :uses [type names]}}."
  [text]
  (let [defs (->> (parse text) (iterate z/right) (take-while some?) (keep type-def))
        names (set (map :sym defs))]
    (into {}
          (for [{:keys [sym value-loc]} defs]
            [sym {:text (form-text value-loc)
                  :uses (->> (symbols-in value-loc) (filter names) distinct vec)}]))))

(defn where
  "Every type `self` uses, all the way down, breadth first, each once."
  [self types]
  (loop [queue (get-in types [self :uses])
         seen #{self}
         found []]
    (if (empty? queue)
      found
      (let [[sym & more] queue]
        (if (contains? seen sym)
          (recur (vec more) seen found)
          (recur (into (vec more) (get-in types [sym :uses]))
                 (conj seen sym)
                 (conj found sym)))))))

(defn type-block
  "The generated part of type `self`'s docstring: the marker, then a clojure
   block of its schema and each type it uses with theirs."
  [self types]
  (str marker "\n```clojure\n" (get-in types [self :text])
       (apply str (map (fn [sym] (str "\n\n;; " sym "\n" (get-in types [sym :text]))) (where self types)))
       "\n```"))

(defn- escape [text]
  (-> text (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")))

(defn- indent [text]
  (->> (str/split-lines text)
       (map (fn [line] (if (str/blank? line) "" (str "   " line))))
       (str/join "\n")))

(defn docstring-source
  "The source of a docstring (with its quotes) whose source so far is `old`:
   the text before the marker, then `block`."
  [old block]
  (let [inner (subs old 1 (dec (count old)))
        prose (-> (str/split inner (re-pattern (str "\n[ \t]*" marker "\n")) 2)
                  first
                  str/trimr)]
    (str "\"" prose "\n\n" (-> block escape indent) "\"")))

(defn sync-text
  "The source `text` of bucket.types with every type's docstring regenerated."
  [text]
  (let [types (types-of text)]
    (loop [form (parse text)]
      (let [form (if-let [{:keys [sym doc-loc]} (type-def form)]
                   (z/up (z/replace doc-loc (p/parse-string (docstring-source (z/string doc-loc) (type-block sym types)))))
                   form)]
        (if-let [next-form (z/right form)]
          (recur next-form)
          (z/root-string form))))))

(defn synced-sources
  "{types-file new-text} when its docstrings are stale, else {}."
  []
  (let [text (slurp types-file)
        synced (sync-text text)]
    (if (= text synced) {} {types-file synced})))

(defn- rest-arg? [arg]
  (and (map? arg) (= :rest (:op arg))))

(defn kondo-args
  "`args` as clj-kondo reads them: what malli gives up to its first rest (a
   rest only ends a list, of one type), then any arguments."
  [args]
  (if (or (not (vector? args)) (not-any? rest-arg? args))
    args
    (conj (vec (take-while (complement rest-arg?) args)) {:op :rest :spec :any})))

(defn kondo-arity
  "An arity as clj-kondo reads it. A varargs arity keeps its first
   :min-arity arguments, then takes any: malli gives keyword options it
   can't express (an options map, or pairs) as one argument."
  [k arity]
  (if (= :varargs k)
    (update arity :args (fn [args]
                          (conj (vec (take (:min-arity arity) (remove rest-arg? args)))
                                {:op :rest :spec :any})))
    (update arity :args kondo-args)))

(defn ifn-types
  "`x` with each function type :fn as :ifn (bucket calls vars and keywords
   too); a map's keys are left alone, so an entry's :fn key stays."
  [x]
  (cond
    (= :fn x) :ifn
    (map? x) (reduce-kv (fn [m k v] (assoc m k (ifn-types v))) x x)
    (vector? x) (mapv ifn-types x)
    (seq? x) (map ifn-types x)
    :else x))

(defn kondo-types
  "malli's clj-kondo `config`, with a function type :ifn and each argument
   list one clj-kondo can read."
  [config]
  (let [fixed (ifn-types config)]
    (update-in fixed [:linters :type-mismatch :namespaces]
               (fn [namespaces]
                 (update-vals namespaces
                              (fn [functions]
                                (update-vals functions
                                             (fn [function]
                                               (update function :arities
                                                       (fn [arities]
                                                         (reduce-kv (fn [m k arity] (assoc m k (kondo-arity k arity)))
                                                                    arities arities)))))))))))

(defn kondo-config
  "clj-kondo's type config, made by malli from every function's {:malli/schema}."
  []
  ((requiring-resolve 'schema-check/register!))
  (let [collect (requiring-resolve 'malli.clj-kondo/collect)
        linter-config (requiring-resolve 'malli.clj-kondo/linter-config)
        pprint (requiring-resolve 'fipp.edn/pprint)]
    (str ";; Made by `bb types:sync` from the {:malli/schema} of bucket's functions: don't edit.\n"
         (with-out-str (pprint (kondo-types (linter-config (collect))) {:width 120})))))

(defn -main
  "Write what is stale; with --check, only say what is and exit 1."
  [& args]
  (let [check? (= ["--check"] args)
        stale (cond-> (synced-sources)
                (not= (when (fs/exists? kondo-file) (slurp kondo-file)) (kondo-config))
                (assoc kondo-file (kondo-config)))]
    (doseq [[path text] stale]
      (if check?
        (println "stale:" path)
        (do (fs/create-dirs (fs/parent path))
            (spit path text)
            (println "wrote" path))))
    (when (and check? (seq stale))
      (println "run bb types:sync to update them")
      (System/exit 1))))
