(ns bucket.util.vars
  "Finding the functions of a namespace.")

(defn- plain-function-var?
  "Does var `v` hold a plain function: bound, a fn, not a macro?"
  [v]
  (and (bound? v)
       (fn? @v)
       (not (:macro (meta v)))))

(defn name-key
  "The name of var `v` as a keyword: #'my.ns/parse-line -> :parse-line."
  [v]
  (-> v
      meta
      :name
      keyword))

(defn function-vars
  "The public vars of loaded namespace `ns-sym` holding plain functions, sorted; throws when not loaded."
  [ns-sym]
  (when-not (find-ns ns-sym)
    (throw (ex-info (str "no namespace " ns-sym " is loaded; require it first")
                    {:ns ns-sym})))
  (->> ns-sym
       ns-publics
       (sort-by key)
       vals
       (filter plain-function-var?)))
