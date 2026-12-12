(ns harness
  "Shared harness for the example reports (examples/usecases.clj,
   examples/wrapping.clj). Each case is a form that is shown verbatim, run,
   and rendered with its real result; a `:check` returning a string flags
   behaviour that looks wrong."
  (:require [clojure.pprint :as pp]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(def cases (atom []))
(def section (atom nil))

(defmacro uc
  "Register a use case. `code` is a single form; it is shown verbatim (pretty
   printed) and run. `check` is (fn [{:keys [value thrown out]}]) -> problem
   string or nil."
  [title & {:keys [expect code check timeout-ms]}]
  `(swap! cases conj {:section @section
                      :title ~title
                      :expect ~expect
                      :timeout-ms ~timeout-ms
                      :form '~code
                      :run (fn [] ~code)
                      :check ~check}))

(defn bucket-like? [x] (and (map? x) (contains? x :id) (contains? x :logs) (contains? x :errors)))

(defn compact-throwables
  "Show exceptions as #<Class: message> instead of full stack traces."
  [x]
  (walk/postwalk (fn [form] (if (instance? Throwable form)
                              (symbol (str "#<" (.getSimpleName (class form)) ": " (ex-message form) ">"))
                              form))
                 x))

(defn short-id
  "Last 6 characters of a ULID (the first ones are a timestamp, nearly equal
   for buckets made in the same run)."
  [id]
  (if (string? id) (str "…" (subs id (max 0 (- (count id) 6)))) (pr-str id)))

(defn render-errors [errors]
  (if (empty? errors)
    "none"
    (str/join "\n       "
              (for [{:keys [exception message data bucket]} errors]
                (str (when exception (str (.getSimpleName (class exception)) ": "))
                     (or message (when (some? data) (pr-str data)) "(no details)")
                     (when bucket (str "   [from " (short-id bucket) "]")))))))

(defn render-logs [logs]
  (if (empty? logs)
    ["  (no logs)"]
    (for [{:keys [depth level value bucket]} logs]
      (str "  " (format "%-10s" (str "[" (when level (name level)) "]"))
           (apply str (repeat (* 4 (or depth 0)) " ")) value
           (when bucket (str "   [from " (short-id bucket) "]"))))))

(defn render-bucket [bk]
  (str/join "\n"
            (concat [(str "value:  " (pr-str (:value bk)))
                     (str "errors: " (render-errors (:errors bk)))
                     (str "meta:   " (pr-str (:meta bk)))
                     (str "name:   " (if (contains? bk :name) (pr-str (:name bk)) "(none)") "   id: " (short-id (:id bk))
                          (when-let [extra (seq (remove #{:id :name :meta :value :logs :errors} (keys bk)))]
                            (str "   extra keys: " (pr-str (vec extra)))))
                     "logs:"]
                    (render-logs (:logs bk)))))

(defn render-result [v]
  (cond
    (bucket-like? v) (render-bucket v)
    (and (map? v) (::multi v)) (str/join "\n\n" (for [[k x] (dissoc v ::multi)]
                                                 (str ";; " (name k) "\n" (render-result x))))
    :else (str/trim (with-out-str (pp/pprint (compact-throwables v))))))

(defn multi
  "Show several labelled results in one case."
  [& kvs]
  (assoc (apply array-map kvs) ::multi true))

(defn render-code [form]
  (binding [pp/*print-right-margin* 90]
    (str/trim (with-out-str (pp/with-pprint-dispatch pp/code-dispatch (pp/pprint form))))))

(def ^:dynamic *timeout-ms*
  "A case still running after this long is reported as timed out."
  20000)

(defn run-case [{:keys [run check timeout-ms] :as c}]
  (let [out (java.io.StringWriter.)
        task (future (binding [*out* out]
                       (try {:value (run)}
                            (catch Throwable t {:thrown t}))))
        limit (or timeout-ms *timeout-ms*)
        res (deref task limit {:timeout limit})
        _ (when (:timeout res) (future-cancel task))
        res (assoc res :out (str out))
        problem (when check
                  (try (check res)
                       (catch Throwable t (str "check itself failed: " (ex-message t)))))]
    (assoc c :result res :problem problem)))

(defn fence [lang s] (str "```" lang "\n" s "\n```\n"))

(defn anchor [title]
  (-> title
      str/lower-case
      (str/replace #"[^a-z0-9 -]" "")
      (str/replace " " "-")))

(defn md-case [i {:keys [title expect form result problem]}]
  (let [{:keys [value thrown out]} result]
    (str "### " i ". " title (when problem " ⚠️") "\n\n"
         "**A person would expect:** " expect "\n\n"
         (fence "clojure" (render-code form))
         (when-not (str/blank? out)
           (str "\n**stdout:**\n\n" (fence "" (str/trimr out))))
         "\n"
         (cond
           (:timeout result)
           (str "**Timed out** after " (:timeout result) " ms (still running).\n")
           thrown
           (str "**Threw:** `" (.getName (class thrown)) "`: " (ex-message thrown) "\n")
           :else
           (str "**Result:**\n\n" (fence "" (render-result value))))
         (when problem (str "\n> ⚠️ **Possible bug:** " problem "\n"))
         "\n")))

(defn write-report
  "Write `results` to `path` as markdown. `title` heads the page; `intro` is
   markdown shown before the flagged list."
  [results path & {:keys [title intro] :or {title "Bucket use cases" intro ""}}]
  (let [numbered (map-indexed (fn [i c] [(inc i) c]) results)
        flagged (filter (comp :problem second) numbered)]
    (spit path
          (str "# " title "\n\n"
               intro
               "Every output below is real. Ids are shortened to their last 6 characters, and log lines show `[level]` and then the indented message.\n\n"
               "## Flagged behaviour (" (count flagged) ")\n\n"
               (apply str (for [[i {:keys [title problem]}] flagged]
                            (str "- **[" i ". " title "](#" (anchor (str i ". " title " ⚠️")) ")**: " problem "\n")))
               "\n"
               (apply str
                      (for [items (partition-by (comp :section second) numbered)]
                        (str "## " (:section (second (first items))) "\n\n"
                             (apply str (for [[i c] items] (md-case i c))))))))
    (count flagged)))

