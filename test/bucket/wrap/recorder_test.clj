(ns bucket.wrap.recorder-test
  (:require [bucket :as bucket]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.wrap.recorder :as recorder]
            [clojure.test :refer [deftest is testing]]))

(def ^:private place
  "A call at depth 2 with its body at 3, returning to \"outer\"."
  {:call-depth 2 :body-depth 3 :caller "outer"})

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
    (is (= (str "[{:host \"db.local\",\n"
                "        :conn-str <redacted>,\n"
                "        :opts {:conn-str <redacted>, :retries 3}}\n"
                "       7]")
           (recorder/render-args [cfg 7] [] #{:conn-str}))))
  (testing "keys in bucket.log.secret/*secret-keys* too"
    (binding [secret/*secret-keys* #{:conn-str}]
      (is (not (re-find #"postgres|again" (recorder/render-args [cfg] [] #{}))))))
  (testing "marked values"
    (is (= "[<redacted>]" (recorder/render-args [(secret/mark "hunter2")] [] #{}))))
  (testing "within limits"
    (is (= "[(0 1 ...+8)]" (recorder/render-args [(range 10)] [{:max-items 2}] #{}))))
  (testing "long argument lists over several lines, aligned after the label"
    (is (= (str "[[{:name \"Ann\", :email \"ann@example.com\", :age 34}\n"
                "        {:name \"Bob\", :age 40}]]")
           (recorder/render-args [[{:name "Ann" :email "ann@example.com" :age 34}
                                   {:name "Bob" :age 40}]]
                                 [] #{})))))

(deftest pretty-text
  (is (= "{:a 1}" (@#'recorder/pretty-text {:a 1}))))

(deftest align-under-label
  (is (= "{:a 1,\n            :b 2}" (@#'recorder/align-under-label "returning: " "{:a 1,\n :b 2}")))
  (is (= "[1\n       2]" (@#'recorder/align-under-label "args: " "[1\n 2]")))
  (is (= "3" (@#'recorder/align-under-label "returning: " "3"))))

(deftest render-pretty
  (testing "short values on one line"
    (is (= "{:a 1}" (@#'recorder/render-pretty "x: " {:a 1} [] #{}))))
  (testing "secrets redacted, within limits"
    (is (= "{:pw <redacted>, :xs [0 1 ...+8]}"
           (@#'recorder/render-pretty "x: " {:pw "p" :xs (vec (range 10))} [{:max-items 2}] #{:pw}))))
  (testing "long values aligned after the label"
    (is (re-find #"\n {4}\S" (@#'recorder/render-pretty "x: " (zipmap (range 12) (repeat "a value of some length")) [] #{})))))

(deftest render-return
  (testing "short values on one line"
    (is (= "{:total 3}" (recorder/render-return {:total 3} [] #{}))))
  (testing "long values over several lines, aligned after the label"
    (let [text (recorder/render-return (zipmap (range 12) (repeat "a value of some length")) [] #{})]
      (is (re-find #"\n {11}" text)))))

(deftest layout
  (testing "the body is one level deeper than the call"
    (binding [entry/*caller* "outer"]
      (is (= {:call-depth 2 :body-depth 3 :caller "outer"}
             (recorder/layout [{:depth 2 :value "pre"}] {:log-function? true})))))
  (testing "with no logs, the call starts at bucket.log.entry/*depth*"
    (is (= 0 (:call-depth (recorder/layout [] {:log-function? true}))))
    (binding [entry/*depth* 2]
      (is (= 2 (:call-depth (recorder/layout [] {:log-function? true}))))))
  (testing "without --> / <-- lines the body stays at the call's depth"
    (is (= 0 (:body-depth (recorder/layout [] {:log-function? false}))))))

(deftest enter-entry
  (is (= {:value "--> f" :depth 2 :call {:event :enter :fn "f"}}
         (@#'recorder/enter-entry place "f"))))

(deftest exit-entry
  (is (= {:value "<-- f (outer)" :depth 2 :call {:event :exit :fn "f"}}
         (@#'recorder/exit-entry place "f" nil)))
  (is (= {:event :exit :fn "f" :error "bad"}
         (:call (@#'recorder/exit-entry place "f" [{:message "bad"}])))
      "a failed call says why"))

(deftest body-entry
  (is (= {:value "x" :depth 3 :check-secrets? true} (@#'recorder/body-entry place "x" true))))

(deftest args-entry
  (is (= {:value "args: [1]" :depth 3 :check-secrets? false}
         (@#'recorder/args-entry place [1] {:secret-keys #{} :check-secrets? false}))))

(deftest return-entry
  (is (= {:value "returning: 2" :depth 3 :check-secrets? true}
         (@#'recorder/return-entry place 2 {:secret-keys #{} :check-secrets? true}))))

(deftest output-entry
  (is (= {:value "password=x" :depth 3} (@#'recorder/output-entry place "password=x"))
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
  (let [seen (fn [run-around] (run-around (fn [args] [args entry/*depth* entry/*caller*]) [(secret/mark "pw")]))]
    (testing "with --> / <-- lines, nested calls start at the body depth"
      (is (= [["pw"] 3 "f"] (seen (recorder/around place "f" {:log-function? true :unmark-args :auto})))))
    (testing "without them, nothing is bound"
      (is (= [["pw"] 0 nil] (seen (recorder/around place "f" {:log-function? false :unmark-args :auto})))))
    (testing ":unmark-args :never passes marked values as they are"
      (is (secret/secret? (ffirst (seen (recorder/around place "f" {:log-function? false :unmark-args :never}))))))))

(deftest result
  (let [grab (fn [value] (bucket/grab value))
        returned (bucket/grab 1 :logs [{:depth 0 :value "own"}])]
    (is (= returned (recorder/result grab returned)) "a bucket is kept, with its logs")
    (is (= 2 (:value (recorder/result grab 2))))))
