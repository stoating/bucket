(ns bucket.wrap.wrapper.redirect-stdout
  "The redirect-stdout wrapper of wrap's pipeline: printed output becomes log
   entries."
  (:require [bucket.log :as log]
            [bucket.log.entry :as entry]
            [clojure.string :as str]))

(defn- printed-lines
  "The non-blank lines of what was printed into `writer`."
  [writer]
  (->> writer
       str
       str/split-lines
       (remove str/blank?)))

(defn- merge-output
  "`result-logs` (the logs the function returned, which start with
   `initial-logs`) with the printed `lines` inserted right after
   `initial-logs`, each at the indent the next entry would have had."
  [initial-logs result-logs lines]
  (if (empty? lines)
    result-logs
    (let [indent (entry/next-indent initial-logs)
          output-logs (reduce (fn [logs line] (log/log logs line :indent indent))
                              initial-logs
                              lines)
          added-by-f (drop (count initial-logs) result-logs)]
      (vec (concat output-logs added-by-f)))))

(defn redirect-stdout
  "Wrap a function so anything it prints to `*out*` becomes :info log entries,
   one per non-blank line, at the caller's indent.

   Works with both opts-style functions and lifted/bucketized functions since
   they share the same structure (both take/return maps with a `:logs` key).

   The printed lines go before any log entries the function itself added.

   Args:
   - f: function to wrap (takes map with :logs, returns map with :logs)

   Returns: wrapped function that captures output into logs.

   Example:
     (defn plain-fn [x]
       (println \"Processing\" x)
       (* x 2))

     (def captured (redirect-stdout (bucket/bucketize plain-fn)))
     (captured (bucket/grab 5))
     ;; => Bucket with :value 10 and a \"Processing 5\" log entry"
  [f]
  (let [wrapped (fn [input-map]
                  (let [initial-logs (:logs input-map [])
                        writer (java.io.StringWriter.)
                        result (binding [*out* (java.io.PrintWriter. writer true)]
                                 (f input-map))]
                    (->> (printed-lines writer)
                         (merge-output initial-logs (:logs result initial-logs))
                         (assoc result :logs))))]
    (with-meta wrapped (meta f))))
