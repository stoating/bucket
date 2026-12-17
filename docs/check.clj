(ns check
  "Runs every page in docs/: each ```clojure block is evaluated, form by form,
   in a namespace of its own (see `page-requires`). Three kinds of comment
   after a form are checked:

   (f x)
   ;; => {:a 1}          the result, read as EDN and compared with =; when it
   ;;                    has ..., compared as printed text, ... standing for
   ;;                    any text (an id, a time)
   ;; throws: ExceptionInfo: no price for kiwi
   ;;                    the form throws: class name and message
   ;; prints:
   ;;   some line        the whole output, line by line, in order (blank lines
   ;;   ... INFO  :x     and indentation are ignored); ... within a line stands
   ;;   ...              for any text (a timestamp, an id), a line of just ...
   ;;                    for any number of lines (a stack trace)

   Blocks fenced as ```clojure no-run are shown but not run. Prints a report
   and exits 1 when anything fails. Run: clojure -M docs/check.clj"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def page-requires
  "What every page can use without requiring it."
  '[[bucket :as b]
    [bucket.core.monad :as bucket-monad]
    [bucket.error :as error]
    [bucket.export :as export]
    [bucket.log :as log]
    [bucket.log.secret :as secret]
    [bucket.record :as record]
    [bucket.spouts :as spouts]
    [bucket.spouts.reserve :as reserve]
    [bucket.wrap :refer [wrap wrap-ns]]
    [monad.instrument :as instrument]
    [clojure.string :as str]
    [legacy.signup :as legacy]
    [monad]
    [signup]
    [users :refer [ann bob cy dee]]])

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

(defn- throws-start [line]
  (second (re-find #"^\s*;+ throws: (.*)$" line)))

(defn- prints-start? [line]
  (boolean (re-find #"^\s*;+ prints:\s*$" line)))

(defn- comment-or-blank? [line]
  (or (str/blank? line)
      (str/starts-with? (str/trim line) ";")))

(defn annotations
  "The expectations written after a form that ends on `end-line` (1-based):
   {:expected \"edn text\" :throws \"text\" :prints [\"line\" ...]}, :prints
   only when the form has a prints: comment. Reads a trailing comment on the
   form's last line, then the comment lines that follow it."
  [lines end-line]
  (let [trailing (some-> (nth lines (dec end-line) nil) (->> (re-find #";+ => (.*)$")) second)
        following (->> (drop end-line lines)
                       (take-while comment-or-blank?))]
    (loop [[line & more] following
           mode nil
           result (cond-> {} trailing (assoc :expected trailing))]
      (cond
        (nil? line) result
        (expectation-start line) (recur more :expected (assoc result :expected (expectation-start line)))
        (throws-start line) (recur more nil (assoc result :throws (throws-start line)))
        (prints-start? line) (recur more :prints (assoc result :prints []))
        (and (= mode :expected) (continuation line)) (recur more mode (update result :expected str " " (continuation line)))
        (and (= mode :prints) (continuation line)) (recur more mode (update result :prints conj (continuation line)))
        :else (recur more nil result)))))

(defn- line-pattern
  "The matcher of one expected output line: :any-lines for a line of just
   ..., else a regex where ... stands for any text."
  [expected-line]
  (if (= "..." expected-line)
    :any-lines
    (->> (str/split expected-line #"\.\.\." -1)
         (map (fn [part] (java.util.regex.Pattern/quote part)))
         (str/join ".*")
         re-pattern)))

(defn- output-lines
  "The non-blank lines of printed output, trimmed."
  [out]
  (->> (str/split-lines out)
       (map str/trim)
       (remove str/blank?)))

(defn- lines-match?
  "True when `patterns` (from line-pattern) match `lines` one by one."
  [patterns lines]
  (let [[pattern & more-patterns] patterns
        [line & more-lines] lines]
    (cond
      (empty? patterns)       (empty? lines)
      (= :any-lines pattern)  (or (lines-match? more-patterns lines)
                                  (and (seq lines) (lines-match? patterns more-lines)))
      (empty? lines)          false
      (re-matches pattern line) (lines-match? more-patterns more-lines)
      :else                   false)))

(defn- actual-output-comment
  "What a form printed, written as the prints: comment that would match it."
  [out]
  (->> (output-lines out)
       (map (fn [line] (str "      ;;   " line)))
       (str/join "\n")))

(defn- wildcard?
  "Does an expected result use ... for text that changes (ids, times)?"
  [expected]
  (str/includes? expected "..."))

(defn- thrown-text [thrown]
  (str (.getSimpleName (class thrown)) ": " (ex-message thrown)))

(defn- check-form
  "Problems with one evaluated form, as strings."
  [{:keys [result out thrown]} {:keys [expected throws prints]}]
  (concat
   (cond
     (and thrown (not throws))
     [(str "threw " (.getName (class thrown)) ": " (ex-message thrown))]

     (and throws (not thrown))
     [(str "expected it to throw " throws ", but it returned " (pr-str result))]

     (and throws (not= throws (thrown-text thrown)))
     [(str "expected it to throw " throws "\n      got " (thrown-text thrown))])
   (when (and expected (not thrown) (wildcard? expected))
     (when-not (re-matches (line-pattern expected) (pr-str result))
       [(str "expected " expected "\n      got      " (pr-str result))]))
   (when (and expected (not thrown) (not (wildcard? expected)))
     (let [[wanted read-error] (try [(edn/read-string {:default tagged-literal} expected) nil]
                                    (catch Exception e [nil e]))]
       (cond
         read-error [(str "can't read the expected value: " expected)]
         (not= wanted result) [(str "expected " expected "\n      got      " (pr-str result))])))
   (when (and prints (not (lines-match? (map line-pattern prints) (output-lines out))))
     [(str "printed something else; it printed:\n      ;; prints:\n" (actual-output-comment out))])))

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
        ((resolve 'bucket/untrace!))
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
