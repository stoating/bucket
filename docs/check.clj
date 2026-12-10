(ns check
  "Runs every page in docs/: each ```clojure block is evaluated, form by form,
   in a namespace of its own (see `page-requires`). Two kinds of comment after
   a form are checked:

   (f x)
   ;; => {:a 1}          the result, read as EDN and compared with =
   ;; prints:
   ;;   some line        each line must appear in what the form printed
   ;;   ... INFO  :x     a leading ... stands for a timestamp

   Blocks fenced as ```clojure no-run are shown but not run. Prints a report
   and exits 1 when anything fails. Run: clojure -M docs/check.clj"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def page-requires
  "What every page can use without requiring it."
  '[[bucket :as b]
    [bucket.log :as log]
    [bucket.log.secret :as secret]
    [bucket.spouts :as spouts]
    [bucket.spouts.reserve :as reserve]
    [bucket.wrap :refer [wrap]]
    [clojure.string :as str]
    [legacy.shop :as legacy]
    [shop]])

(def block-pattern #"(?s)```clojure( no-run)?\n(.*?)```")

(defn code-blocks
  "The runnable clojure blocks of a page's `text`."
  [text]
  (->> text
       (re-seq block-pattern)
       (remove (fn [[_ no-run]] no-run))
       (map (fn [[_ _ code]] code))))

(defn- expectation-start [line]
  (second (re-find #"^\s*;+ => (.*)$" line)))

(defn- continuation [line]
  (second (re-find #"^\s*;+\s{2,}(\S.*)$" line)))

(defn- prints-start? [line]
  (boolean (re-find #"^\s*;+ prints:\s*$" line)))

(defn- comment-or-blank? [line]
  (or (str/blank? line)
      (str/starts-with? (str/trim line) ";")))

(defn annotations
  "The expectations written after a form that ends on `end-line` (1-based):
   {:expected \"edn text\" :prints [\"line\" ...]}. Reads a trailing comment
   on the form's last line, then the comment lines that follow it."
  [lines end-line]
  (let [trailing (some-> (nth lines (dec end-line) nil) (->> (re-find #";+ => (.*)$")) second)
        following (->> (drop end-line lines)
                       (take-while comment-or-blank?))]
    (loop [[line & more] following
           mode nil
           result (cond-> {:prints []} trailing (assoc :expected trailing))]
      (cond
        (nil? line) result
        (expectation-start line) (recur more :expected (assoc result :expected (expectation-start line)))
        (prints-start? line) (recur more :prints result)
        (and (= mode :expected) (continuation line)) (recur more mode (update result :expected str " " (continuation line)))
        (and (= mode :prints) (continuation line)) (recur more mode (update result :prints conj (continuation line)))
        :else (recur more nil result)))))

(defn- printed-line-present? [out expected-line]
  (let [needle (str/replace expected-line #"^\.\.\.\s*" "")]
    (str/includes? out needle)))

(defn- check-form
  "Problems with one evaluated form, as strings."
  [{:keys [result out thrown]} {:keys [expected prints]}]
  (concat
   (when thrown
     [(str "threw " (.getName (class thrown)) ": " (ex-message thrown))])
   (when (and expected (not thrown))
     (let [[wanted read-error] (try [(edn/read-string {:default tagged-literal} expected) nil]
                                    (catch Exception e [nil e]))]
       (cond
         read-error [(str "can't read the expected value: " expected)]
         (not= wanted result) [(str "expected " expected "\n      got      " (pr-str result))])))
   (->> prints
        (remove (partial printed-line-present? out))
        (map (fn [line] (str "didn't print: " line))))))

(defn- eval-capturing [form]
  (let [writer (java.io.StringWriter.)]
    (try
      (let [result (binding [*out* writer *err* writer] (eval form))]
        {:result result :out (str writer)})
      (catch Throwable t
        {:thrown t :out (str writer)}))))

(defn run-block
  "Evaluate `code` form by form in the current namespace; return problems as
   {:line n :problem s}."
  [code]
  (let [lines (str/split-lines code)
        reader (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. code))]
    (loop [problems []]
      (let [form (read {:eof ::eof :read-cond :allow} reader)]
        (if (= ::eof form)
          problems
          (let [end-line (.getLineNumber reader)
                notes (annotations lines end-line)
                outcome (eval-capturing form)]
            (recur (into problems
                         (map (fn [problem] {:line end-line :problem problem}))
                         (check-form outcome notes)))))))))

(defn run-page
  "Run every block of the page at `path` in a fresh namespace."
  [path]
  (let [page-ns (symbol (str "docs.page." (str/replace (.getName (io/file path)) #"\.md$" "")))]
    (remove-ns page-ns)
    (binding [*ns* (create-ns page-ns)]
      (refer-clojure)
      (apply require page-requires)
      (let [blocks (code-blocks (slurp path))
            problems (->> blocks
                          (map-indexed (fn [i code] (map (fn [p] (assoc p :block (inc i))) (run-block code))))
                          (apply concat)
                          vec)]
        ((resolve 'bucket/unfunnel!))
        {:path path :blocks (count blocks) :problems problems}))))

(defn -main []
  (load-file "docs/setup.clj")
  (let [out-existed? (.exists (io/file "out"))
        docs-out-existed? (.exists (io/file "out/docs"))
        pages (->> (.listFiles (io/file "docs"))
                   (filter (fn [file] (str/ends-with? (.getName file) ".md")))
                   (remove (fn [file] (= "README.md" (.getName file))))
                   (sort-by (fn [file] (.getName file)))
                   (map str))
        results (mapv run-page pages)
        failed (filter (fn [result] (seq (:problems result))) results)]
    (doseq [{:keys [path blocks problems]} results]
      (println (str (if (seq problems) "FAIL " "ok   ") path " (" blocks " blocks)"))
      (doseq [{:keys [block line problem]} problems]
        (println (str "     block " block ", line " line ": " problem))))
    (when-not docs-out-existed?
      (doseq [file (reverse (file-seq (io/file "out/docs")))]
        (io/delete-file file true)))
    (when-not out-existed?
      (io/delete-file (io/file "out") true))
    (println (str (count pages) " pages, " (count failed) " failing"))
    (shutdown-agents)
    (System/exit (if (seq failed) 1 0))))

(-main)
