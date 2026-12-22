(ns bucket.wrap.collect.record-test
  "Tests of bucket.wrap.collect.record, recording into the trace fill
   collects, one deftest per function: the standard calls first, then the
   edge cases."
  (:require [bucket.record]
            [bucket.wrap.collect.record :as record]
            [bucket.wrap.entries :as entries]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [fill-trace place printed-logs streaming-trace]]))

(deftest first-sighting!
  (testing "standard: true the first time, false for the same throwable after"
    (let [first-sighting! @#'record/first-sighting!
          trace (fill-trace {})
          t (Exception. "x")]
      (is (true? (first-sighting! trace t)))
      (is (false? (first-sighting! trace t)) "the same throwable is reported once"))))

(deftest throw-text
  (testing "standard: the class and message"
    (is (= "ExceptionInfo: negative" (@#'record/throw-text (ex-info "negative" {})))))
  (testing "edge: no message"
    (is (= "IllegalStateException" (@#'record/throw-text (IllegalStateException.))))))

(deftest record!
  (testing "standard: an entry appended to the trace"
    (let [trace (fill-trace {})]
      (record/record! trace {:depth 4 :value "x" :kind :output :fn "f"})
      (is (= [[4 :info "x" :output "f"]]
             (map (juxt :depth :level :value :kind :fn) @(:logs trace))))))
  (testing "standard: and streamed, as it is in the trace"
    (let [streamed (atom [])
          trace (streaming-trace streamed)]
      (record/record! trace {:depth 4 :value "x"})
      (is (identical? (first @(:logs trace)) (first @streamed)))))
  (testing "edge: nil records nothing"
    (let [trace (fill-trace {})]
      (record/record! trace nil)
      (is (= [] @(:logs trace))))))

(deftest record-throw!
  (testing "standard: what was thrown is said once, where it was thrown; every call it leaves says so"
    (let [trace (fill-trace {})
          place (place {:call-depth 4 :body-depth 5 :caller "g"})
          boom (ex-info "no" {})]
      (record/record-throw! trace place "f" boom)
      (record/record-throw! trace (assoc place :caller nil) "h" boom)
      (is (= [[5 :error "threw ExceptionInfo: no" nil nil nil]
              [4 :info nil "g" true {:event :exit :fn "f" :error "ExceptionInfo: no"}]
              [4 :info nil nil true {:event :exit :fn "h" :error "ExceptionInfo: no"}]]
             (map (juxt :depth :level :value :caller :threw? :call) @(:logs trace)))
          "what was thrown is said once, where it was thrown; every call it leaves says so"))))

(deftest record-value!
  (testing "standard: through the recording function, secrets redacted; a value that throws while recorded is unloggable, and the call goes on"
    (let [trace (fill-trace {:record-fn (bucket.record/standard :limits {:realize :all})})]
      (record/record-value! trace (entries/raw-entry :args 1 "f" [1 {:pw "p"}]))
      (record/record-value! trace (entries/raw-entry :args 1 "f" [(map (fn [_] (throw (ex-info "lazy" {}))) [1])]))
      (is (= [[:args "f" [1 {:pw '<redacted>}] nil]
              [:args "f" nil "ExceptionInfo"]]
             (map (juxt :kind :fn :value :unloggable) @(:logs trace)))
          "a value that throws while it is recorded is unloggable, and the call goes on"))))

(deftest return-entry
  (testing "standard: as wrap makes it: handed up, a view, a view that throws"
    (let [handed [1]
          place (place {:returned-inside (atom handed)})
          trace (fill-trace {})
          entries [(record/return-entry trace place "f" nil handed)
                   (record/return-entry trace place "f" count [1])
                   (record/return-entry trace place "f" (fn [_] (throw (ex-info "no" {}))) 1)]]
      (doseq [e entries] (record/record! trace e))
      (is (= ["returning: (passing previous result)" "returning: 1" "returning: <could not be logged: ExceptionInfo>"]
             (map :value (printed-logs @(:logs trace))))))))
