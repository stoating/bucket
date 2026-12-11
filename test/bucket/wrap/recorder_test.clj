(ns bucket.wrap.recorder-test
  (:require [bucket :as bucket]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.wrap.recorder :as recorder]
            [clojure.test :refer [deftest is testing]]))

(def ^:private place
  "A call at indent 2 with its body at 6, returning to \"outer\"."
  {:call-indent 2 :body-indent 6 :caller "outer"})

(def ^:private cfg
  {:host "db.local"
   :conn-str "postgres://u@h/db"
   :opts {:conn-str "again" :retries 3}})

(deftest redacting
  (is (= "{:conn-str <redacted>, :host \"db\"}"
         (pr-str ((@#'recorder/redacting #{:conn-str}) {:conn-str "x" :host "db"})))))

(deftest render-args
  (testing "the argument list, as a vector"
    (is (= "[1 \"bar\"]" (recorder/render-args '(1 "bar") [] #{}))))
  (testing "values under secret keys are redacted at any depth"
    (is (= "[{:host \"db.local\", :conn-str <redacted>, :opts {:conn-str <redacted>, :retries 3}} 7]"
           (recorder/render-args [cfg 7] [] #{:conn-str}))))
  (testing "keys in bucket.log.secret/*secret-keys* too"
    (binding [secret/*secret-keys* #{:conn-str}]
      (is (not (re-find #"postgres|again" (recorder/render-args [cfg] [] #{}))))))
  (testing "marked values"
    (is (= "[<redacted>]" (recorder/render-args [(secret/mark "hunter2")] [] #{}))))
  (testing "within limits"
    (is (= "[(0 1 ...+8)]" (recorder/render-args [(range 10)] [{:max-items 2}] #{})))))

(deftest pretty-text
  (is (= "{:a 1}" (@#'recorder/pretty-text {:a 1}))))

(deftest align-under-label
  (is (= "{:a 1,\n            :b 2}" (@#'recorder/align-under-label "{:a 1,\n :b 2}")))
  (is (= "3" (@#'recorder/align-under-label "3"))))

(deftest render-return
  (testing "short values on one line"
    (is (= "{:total 3}" (recorder/render-return {:total 3} [] #{}))))
  (testing "long values over several lines, aligned after the label"
    (let [text (recorder/render-return (zipmap (range 12) (repeat "a value of some length")) [] #{})]
      (is (re-find #"\n {11}" text)))))

(deftest layout
  (testing "the body is `spacing` in from the call's indent"
    (binding [entry/*caller* "outer"]
      (is (= {:call-indent 6 :body-indent 10 :caller "outer"}
             (recorder/layout [{:indent 6 :value "pre"}] {:log-function? true :spacing 4})))))
  (testing "with no logs, the call starts at bucket.log.entry/*indent*"
    (is (= 0 (:call-indent (recorder/layout [] {:log-function? true :spacing 4}))))
    (binding [entry/*indent* 8]
      (is (= 8 (:call-indent (recorder/layout [] {:log-function? true :spacing 4}))))))
  (testing "without --> / <-- lines the body stays at the call's indent"
    (is (= 0 (:body-indent (recorder/layout [] {:log-function? false :spacing 4}))))))

(deftest enter-entry
  (is (= {:value "--> f" :indent 2 :indent-next 6 :call {:event :enter :fn "f"}}
         (@#'recorder/enter-entry place "f"))))

(deftest exit-entry
  (is (= {:value "<-- f (outer)" :indent 2 :indent-next 2 :call {:event :exit :fn "f"}}
         (@#'recorder/exit-entry place "f" nil)))
  (is (= {:event :exit :fn "f" :error "bad"}
         (:call (@#'recorder/exit-entry place "f" [{:message "bad"}])))
      "a failed call says why"))

(deftest body-entry
  (is (= {:value "x" :indent 6 :indent-next 6 :check-secrets? true} (@#'recorder/body-entry place "x" true))))

(deftest args-entry
  (is (= {:value "args: [1]" :indent 6 :indent-next 6 :check-secrets? false}
         (@#'recorder/args-entry place [1] {:secret-keys #{} :check-secrets? false}))))

(deftest return-entry
  (is (= {:value "returning: 2" :indent 6 :indent-next 6 :check-secrets? true}
         (@#'recorder/return-entry place 2 {:secret-keys #{} :check-secrets? true}))))

(deftest output-entry
  (is (= {:value "password=x" :indent 6} (@#'recorder/output-entry place "password=x"))
      "printed output is not checked for secrets"))

(deftest entry
  (let [all (recorder/entry place recorder/defaults)
        none (recorder/entry place (assoc recorder/defaults :log-function? false :log-args? false :log-return? false))]
    (testing "every event, by default"
      (is (= ["--> f" "args: [1]" "a line" "returning: 2" "<-- f (outer)"]
             (map (comp :value all) [[:enter "f"] [:args [1]] [:output "a line"] [:return 2] [:exit "f" nil]]))))
    (testing "the options leave events out; output stays"
      (is (= [nil nil "a line" nil nil]
             (map (comp :value none) [[:enter "f"] [:args [1]] [:output "a line"] [:return 2] [:exit "f"]]))))))

(deftest reveal-marked
  (testing "marked arguments reach run unwrapped, hidden from entries made meanwhile"
    (let [seen (atom nil)
          run (fn [args]
                (reset! seen {:args args :log (:value (entry/make "token hunter2"))}))]
      (@#'recorder/reveal-marked run [(secret/mark "hunter2") 1])
      (is (= ["hunter2" 1] (:args @seen)))
      (is (not (re-find #"hunter2" (:log @seen))))))
  (testing "nothing marked: run gets the arguments as they are"
    (is (= [1 2] (@#'recorder/reveal-marked identity [1 2])))))

(deftest around
  (let [seen (fn [run-around] (run-around (fn [args] [args entry/*indent* entry/*caller*]) [(secret/mark "pw")]))]
    (testing "with --> / <-- lines, nested calls start at the body indent"
      (is (= [["pw"] 6 "f"] (seen (recorder/around place "f" {:log-function? true :unmark-args :auto})))))
    (testing "without them, nothing is bound"
      (is (= [["pw"] 0 nil] (seen (recorder/around place "f" {:log-function? false :unmark-args :auto})))))
    (testing ":unmark-args :never passes marked values as they are"
      (is (secret/secret? (ffirst (seen (recorder/around place "f" {:log-function? false :unmark-args :never}))))))))

(deftest result
  (let [grab (fn [value] (bucket/grab value))
        returned (bucket/grab 1 :logs [{:indent 0 :value "own"}])]
    (is (= returned (recorder/result grab returned)) "a bucket is kept, with its logs")
    (is (= 2 (:value (recorder/result grab 2))))))
