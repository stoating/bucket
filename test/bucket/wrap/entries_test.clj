(ns bucket.wrap.entries-test
  "Tests of bucket.wrap.entries, the entries of a traced call, one deftest
   per var: the standard calls first, then the edge cases."
  (:require [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.record :as record]
            [bucket.wrap.entries :as entries]
            [clojure.test :refer [deftest is testing]]))

(def ^:private place
  "A call at depth 2 with its body at 3, returning to \"outer\", called
   from no traced call."
  {:call-depth 2 :body-depth 3 :caller "outer" :returned-inside (atom nil) :caller-returns nil})

(deftest recorded
  (let [raw {:kind :args :fn "f" :depth 3 :value [{:password "p"} (vec (range 10))]}]
    (testing "standard: by default the whole value, copied and redacted"
      (is (= {:kind :args :fn "f" :depth 3 :value [{:password '<redacted>} (vec (range 10))]}
             (entries/recorded nil raw))))
    (testing "standard: as the recording function keeps it, within its :limits"
      (is (= [{:password '<redacted>} [0 1 '...+8]]
             (:value (entries/recorded (record/standard :limits {:max-items 2}) raw))))
      (is (nil? (entries/recorded (record/standard :args? false) raw)) "left out"))
    (testing "edge: what it returns is still redacted, and keeps raw's kind, fn and depth"
      (is (= {:kind :args :fn "f" :depth 3 :value {:token '<redacted>}}
             (entries/recorded (fn [entry] (assoc entry :value {:token "t"} :kind :exit :depth 0)) raw))))
    (testing "edge: a recording function that throws: its class, the call goes on"
      (is (= {:kind :args :fn "f" :depth 3 :value nil :unloggable "ExceptionInfo"}
             (entries/recorded (fn [_] (throw (ex-info "no" {}))) raw))))
    (testing "edge: realizing that throws, throws"
      (is (thrown? ArithmeticException
                   (entries/recorded (record/standard :limits {:realize :all})
                                     (assoc raw :value (map (fn [x] (/ 1 x)) [0]))))))))

(deftest *nested-return*
  (testing "standard: nil outside a traced call"
    (is (nil? entries/*nested-return*))))

(deftest layout
  (testing "standard: the body is one level deeper than the call"
    (binding [entry/*caller* "outer"]
      (is (= {:call-depth 2 :body-depth 3 :caller "outer"}
             (-> (entries/layout [{:depth 2 :time 0 :level :info :value "pre"}])
                 (select-keys [:call-depth :body-depth :caller]))))))
  (testing "standard: a fresh atom for nested returns, and the caller's to hand up to"
    (let [caller-returns (atom nil)
          laid-out (binding [entries/*nested-return* caller-returns]
                     (entries/layout []))]
      (is (nil? @(:returned-inside laid-out)))
      (is (identical? caller-returns (:caller-returns laid-out)))))
  (testing "edge: with no logs, the call starts at bucket.log.entry/*depth*"
    (is (= 0 (:call-depth (entries/layout []))))
    (binding [entry/*depth* 2]
      (is (= 2 (:call-depth (entries/layout [])))))))

(deftest enter-entry
  (testing "standard: the --> entry at the call's depth, marked"
    (is (= {:kind :enter :fn "f" :value nil :depth 2 :call {:event :enter :fn "f"}}
           (entries/enter-entry place "f")))))

(deftest exit-entry
  (testing "standard: the <-- entry, naming its caller"
    (is (= {:kind :exit :fn "f" :caller "outer" :value nil :depth 2
            :call {:event :exit :fn "f"}}
           (entries/exit-entry place "f"))))
  (testing "standard: a failed call says why"
    (is (= {:event :exit :fn "f" :error "bad"} (:call (entries/exit-entry place "f" "bad")))))
  (testing "edge: no :caller at the top"
    (is (not (contains? (entries/exit-entry (assoc place :caller nil) "f") :caller)))))

(deftest raw-entry
  (testing "standard: an args: or output entry before it is recorded"
    (is (= {:kind :args :fn "f" :value [1] :depth 3} (entries/raw-entry :args 3 "f" [1]))))
  (testing "standard: recorded, marked values redacted"
    (is (= {:kind :args :fn "f" :value [1 '<redacted>] :depth 3}
           (entries/recorded nil (entries/raw-entry :args 3 "f" [1 (secret/mark "pw")]))))
    (is (= {:kind :output :fn "f" :value "a line" :depth 3}
           (entries/recorded nil (entries/raw-entry :output 3 "f" "a line")))))
  (testing "edge: a recording function leaving the kind out"
    (is (nil? (entries/recorded (record/standard :args? false) (entries/raw-entry :args 3 "f" [1])))))
  (testing "edge: secret-looking text is redacted"
    (is (= "token=<redacted>" (:value (entries/recorded nil (entries/raw-entry :output 3 "f" "token=abc")))))))

(deftest or-unloggable
  (let [raw (entries/raw-entry :args 1 "f" 0)]
    (testing "standard: what the thunk makes"
      (is (= {:kind :args :value 1} (entries/or-unloggable raw (fn [] {:kind :args :value 1})))))
    (testing "edge: a thunk that throws: the raw entry, no value, the exception's class"
      (is (= (assoc raw :value nil :unloggable "ExceptionInfo")
             (entries/or-unloggable raw (fn [] (throw (ex-info "no" {})))))))))

(deftest inside
  (testing "standard: f run at the body depth, named as the caller, with its own atom for nested returns"
    (let [returned-inside (atom nil)]
      (is (= [3 "f" returned-inside]
             (entries/inside (assoc place :returned-inside returned-inside) "f"
                             (fn [] [entry/*depth* entry/*caller* entries/*nested-return*])))))))
