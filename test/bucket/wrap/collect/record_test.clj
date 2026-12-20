(ns bucket.wrap.collect.record-test
  "Helpers in bucket.wrap.collect.record."
  (:require [bucket.record]
            [bucket.wrap.collect.record :as record]
            [bucket.wrap.entries :as entries]
            [clojure.test :refer [deftest is]]
            [test-helpers :refer [printed-logs]]))

(deftest first-sighting!
  (let [first-sighting! @#'record/first-sighting!
        trace {:seen (atom #{})}
        t (Exception. "x")]
    (is (true? (first-sighting! trace t)))
    (is (false? (first-sighting! trace t)) "the same throwable is reported once")))

(deftest throw-text
  (is (= "ExceptionInfo: negative" (@#'record/throw-text (ex-info "negative" {}))))
  (is (= "IllegalStateException" (@#'record/throw-text (IllegalStateException.)))))

(deftest record!
  (let [trace {:logs (atom [])}]
    (record/record! trace {:depth 4 :value "x" :kind :output :fn "f"})
    (is (= [[4 :info "x" :output "f"]]
           (map (juxt :depth :level :value :kind :fn) @(:logs trace))))))

(deftest record-throw!
  (let [trace {:logs (atom []) :seen (atom #{})}
        place {:call-depth 4 :body-depth 5 :caller "g"}
        boom (ex-info "no" {})]
    (record/record-throw! trace place "f" boom)
    (record/record-throw! trace (dissoc place :caller) "h" boom)
    (is (= [[5 :error "threw ExceptionInfo: no" nil nil nil]
            [4 :info nil "g" true {:event :exit :fn "f" :error "ExceptionInfo: no"}]
            [4 :info nil nil true {:event :exit :fn "h" :error "ExceptionInfo: no"}]]
           (map (juxt :depth :level :value :caller :threw? :call) @(:logs trace)))
        "what was thrown is said once, where it was thrown; every call it leaves says so")))

(deftest record-value!
  (let [trace {:logs (atom []) :record-fn (bucket.record/standard :limits {:realize :all})}]
    (record/record-value! trace (entries/raw-entry :args 1 "f" [1 {:pw "p"}]))
    (record/record-value! trace (entries/raw-entry :args 1 "f" [(map (fn [_] (throw (ex-info "lazy" {}))) [1])]))
    (is (= [[:args "f" [1 {:pw '<redacted>}] nil]
            [:args "f" nil "ExceptionInfo"]]
           (map (juxt :kind :fn :value :unloggable) @(:logs trace)))
        "a value that throws while it is recorded is unloggable, and the call goes on")))

(deftest return-entry
  (let [handed [1]
        place {:body-depth 1 :returned-inside (atom handed)}
        trace {:logs (atom [])}
        entries [(record/return-entry trace place "f" nil handed)
                 (record/return-entry trace place "f" count [1])
                 (record/return-entry trace place "f" (fn [_] (throw (ex-info "no" {}))) 1)]]
    (doseq [e entries] (record/record! trace e))
    (is (= ["returning: (passing previous result)" "returning: 1" "returning: <could not be logged: ExceptionInfo>"]
           (map :value (printed-logs @(:logs trace)))))))
