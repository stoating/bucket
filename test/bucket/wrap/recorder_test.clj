(ns bucket.wrap.recorder-test
  (:require [bucket :as bucket]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [bucket.record :as record]
            [bucket.wrap.recorder :as recorder]
            [clojure.test :refer [deftest is testing]]))

(def ^:private place
  "A call at depth 2 with its body at 3, returning to \"outer\", called
   from no traced call."
  {:call-depth 2 :body-depth 3 :caller "outer" :returned-inside (atom nil) :caller-returns nil})

(deftest reference-tag
  (is (= 'atom (@#'recorder/reference-tag (atom 1))))
  (is (= 'ref (@#'recorder/reference-tag (ref 1))))
  (is (= 'agent (@#'recorder/reference-tag (agent 1))))
  (is (= 'volatile (@#'recorder/reference-tag (volatile! 1))))
  (is (nil? (@#'recorder/reference-tag {:a 1}))))

(deftest array?
  (is (@#'recorder/array? (int-array 2)))
  (is (not (@#'recorder/array? [1 2])))
  (is (not (@#'recorder/array? nil))))

(deftest frozen
  (testing "a reference type as its tag and its value now"
    (is (= "#atom {:n 1}" (pr-str (@#'recorder/frozen nil (atom {:n 1})))))
    (is (= "#atom [0 ...+2]" (pr-str (@#'recorder/frozen {:max-items 1} (atom [0 1 2]))))
        "within the limits"))
  (testing "an array as a vector, a StringBuilder as its text"
    (is (= [1 2] (@#'recorder/frozen nil (int-array [1 2]))))
    (is (= "ab" (@#'recorder/frozen nil (StringBuilder. "ab")))))
  (testing "anything else as it is"
    (is (= {:a 1} (@#'recorder/frozen nil {:a 1})))))

(deftest copied
  (testing "no limits: whole, lazy parts as *limits* allows"
    (is (= (vec (range 100)) (@#'recorder/copied (vec (range 100)) nil)))
    (is (= "<lazy, unrealized>" (pr-str (@#'recorder/copied (map inc [1]) nil)))))
  (testing "limits: cut to them, :realize from *limits* unless given"
    (is (= [0 1 '...+98] (@#'recorder/copied (vec (range 100)) {:max-items 2})))
    (is (= "<lazy, unrealized>" (pr-str (@#'recorder/copied (map inc [1]) {:max-items 2}))))
    (is (= '(2) (@#'recorder/copied (map inc [1]) {:realize :all})))))

(deftest unloggable
  (is (= "ExceptionInfo" (@#'recorder/unloggable (ex-info "no" {})))))

(deftest recorded
  (let [raw {:kind :args :fn "f" :depth 3 :value [{:password "p"} (vec (range 10))]}]
    (testing "by default the whole value, copied and redacted"
      (is (= {:kind :args :fn "f" :depth 3 :value [{:password '<redacted>} (vec (range 10))]}
             (recorder/recorded nil raw))))
    (testing "as the recording function keeps it, within its :limits"
      (is (= [{:password '<redacted>} [0 1 '...+8]]
             (:value (recorder/recorded (record/standard :limits {:max-items 2}) raw))))
      (is (nil? (recorder/recorded (record/standard :args? false) raw)) "left out"))
    (testing "what it returns is still redacted, and keeps raw's kind, fn and depth"
      (is (= {:kind :args :fn "f" :depth 3 :value {:token '<redacted>}}
             (recorder/recorded (fn [entry] (assoc entry :value {:token "t"} :kind :exit :depth 0)) raw))))
    (testing "a recording function that throws: its class, the call goes on"
      (is (= {:kind :args :fn "f" :depth 3 :value nil :unloggable "ExceptionInfo"}
             (recorder/recorded (fn [_] (throw (ex-info "no" {}))) raw))))
    (testing "realizing that throws, throws"
      (is (thrown? ArithmeticException
                   (recorder/recorded (record/standard :limits {:realize :all})
                                      (assoc raw :value (map (fn [x] (/ 1 x)) [0]))))))))

(deftest snapshot
  (testing "data as it is"
    (is (= [1 "two" {:three 3}] (recorder/snapshot [1 "two" {:three 3}]))))
  (testing "marked values, flagged keys and likely secrets redacted"
    (is (= "[<redacted> {:conn-str <redacted>, :password <redacted>, :host \"db\"}]"
           (binding [secret/*secret-keys* #{:conn-str}]
             (pr-str (recorder/snapshot [(secret/mark "pw") {:conn-str "c" :password "p" :host "db"}]))))))
  (testing "revealed secret text hidden"
    (is (= ["Bearer <redacted>"]
           (secret/with-revealed ["s3cr3t"] (fn [] (recorder/snapshot ["Bearer s3cr3t"]))))))
  (testing "an atom keeps the state it had, its value redacted like any other"
    (let [state (atom {:n 1 :api-key "k"})
          kept (recorder/snapshot [state])]
      (swap! state assoc :n 99)
      (is (= "[#atom {:n 1, :api-key <redacted>}]" (pr-str kept)))))
  (testing "lazy parts not realized, so an infinite sequence is safe"
    (is (= "(0 <unrealized>)" (pr-str (recorder/snapshot (let [xs (range)] (dorun 0 xs) xs))))))
  (testing "no size limits: those are the printing's"
    (is (= 100 (count (recorder/snapshot (vec (range 100)))))))
  (testing "a value's own limits are kept for the printing"
    (is (= {::limit/limits false} (meta (recorder/snapshot (limit/unlimited [1])))))))

(defn- counted {:bucket/show-return count} [x] [x x])

(deftest show-return-of
  (testing "the var's :bucket/show-return"
    (is (= count (recorder/show-return-of #'counted))))
  (testing "else nil: the value itself"
    (is (nil? (recorder/show-return-of inc)))))

(deftest passed-on?
  (let [handed [1 2]
        returned-inside (atom handed)]
    (is (recorder/passed-on? returned-inside handed) "the very collection")
    (is (not (recorder/passed-on? returned-inside [1 2])) "an equal one is not handed up")
    (is (not (recorder/passed-on? (atom nil) nil)) "plain values never are")))

(deftest hand-up!
  (let [caller-returns (atom nil)]
    (recorder/hand-up! caller-returns :value)
    (is (= :value @caller-returns)))
  (is (nil? (recorder/hand-up! nil :value)) "at the top there is no one to tell"))

(deftest view-of
  (is (= 2 (recorder/view-of count [1 1])))
  (is (= [1 1] (recorder/view-of nil [1 1])))
  (is (thrown? clojure.lang.ExceptionInfo (recorder/view-of (fn [_] (throw (ex-info "no" {}))) 1))))

(deftest noted-passed?
  (let [handed [1 1]
        returned-inside (atom handed)]
    (is (recorder/noted-passed? returned-inside handed))
    (is (not (recorder/noted-passed? returned-inside [1 1])) "an equal value, not the one handed up")))

(deftest return-data
  (let [raw {:fn "f" :depth 1}]
    (testing "the value as snapshot keeps it, and whether it was handed up"
      (is (= {:kind :return :fn "f" :depth 1 :value {:password '<redacted>}}
             (recorder/return-data nil nil raw {:password "p"})))
      (is (true? (:passed? (recorder/return-data nil nil (assoc raw :passed? true) [1])))))
    (testing "what the view shows"
      (is (= 2 (:value (recorder/return-data nil count raw [1 1])))))
    (testing "the recording function sees the view, and may leave it out"
      (is (= 2 (:value (recorder/return-data (fn [entry] entry) count raw [1 1]))))
      (is (nil? (recorder/return-data (record/standard :return? false) nil raw 1))))
    (testing "a view that throws records its class only"
      (is (= {:kind :return :fn "f" :depth 1 :value nil :unloggable "ExceptionInfo"}
             (recorder/return-data nil (fn [_] (throw (ex-info "no" {}))) raw 2))))))

(deftest layout
  (testing "the body is one level deeper than the call"
    (binding [entry/*caller* "outer"]
      (is (= {:call-depth 2 :body-depth 3 :caller "outer"}
             (-> (recorder/layout [{:depth 2 :value "pre"}])
                 (select-keys [:call-depth :body-depth :caller]))))))
  (testing "a fresh atom for nested returns, and the caller's to hand up to"
    (let [caller-returns (atom nil)
          laid-out (binding [recorder/*nested-return* caller-returns]
                     (recorder/layout []))]
      (is (nil? @(:returned-inside laid-out)))
      (is (identical? caller-returns (:caller-returns laid-out)))))
  (testing "with no logs, the call starts at bucket.log.entry/*depth*"
    (is (= 0 (:call-depth (recorder/layout []))))
    (binding [entry/*depth* 2]
      (is (= 2 (:call-depth (recorder/layout [])))))))

(deftest enter-entry
  (is (= {:kind :enter :fn "f" :value nil :depth 2 :call {:event :enter :fn "f"}}
         (recorder/enter-entry place "f"))))

(deftest exit-entry
  (is (= {:kind :exit :fn "f" :caller "outer" :value nil :depth 2
          :call {:event :exit :fn "f"}}
         (recorder/exit-entry place "f")))
  (is (not (contains? (recorder/exit-entry (assoc place :caller nil) "f") :caller))
      "no :caller at the top")
  (is (= {:event :exit :fn "f" :error "bad"}
         (:call (recorder/exit-entry place "f" "bad")))
      "a failed call says why"))

(deftest raw-entries-recorded
  (is (= {:kind :args :fn "f" :value [1 '<redacted>] :depth 3}
         (recorder/recorded nil (recorder/raw-entry :args 3 "f" [1 (secret/mark "pw")]))))
  (is (nil? (recorder/recorded (record/standard :args? false) (recorder/raw-entry :args 3 "f" [1]))))
  (is (= {:kind :output :fn "f" :value "a line" :depth 3}
         (recorder/recorded nil (recorder/raw-entry :output 3 "f" "a line"))))
  (is (= "token=<redacted>" (:value (recorder/recorded nil (recorder/raw-entry :output 3 "f" "token=abc"))))
      "secret-looking text is redacted"))

(deftest return-raw
  (let [handed [1]
        called {:body-depth 1 :returned-inside (atom handed)}]
    (is (= {:kind :return :fn "f" :depth 1 :value handed :passed? true} (recorder/return-raw called "f" handed)))
    (is (= {:kind :return :fn "f" :depth 1 :value [1]} (recorder/return-raw called "f" [1])))))

(deftest or-unloggable
  (is (= {:kind :args :value 1} (recorder/or-unloggable {:kind :args :value 0} (fn [] {:kind :args :value 1}))))
  (is (= {:kind :args :value nil :unloggable "ExceptionInfo"}
         (recorder/or-unloggable {:kind :args :value 0} (fn [] (throw (ex-info "no" {})))))))

(deftest inside
  (let [returned-inside (atom nil)]
    (is (= [3 "f" returned-inside]
           (recorder/inside {:body-depth 3 :returned-inside returned-inside} "f"
                            (fn [] [entry/*depth* entry/*caller* recorder/*nested-return*]))))))

(deftest returned
  (let [caller-returns (atom nil)
        called {:call-depth 0 :body-depth 1 :returned-inside (atom nil) :caller-returns caller-returns}]
    (is (= {:kind :return :fn "f" :value [1] :depth 1}
           (@#'recorder/returned called "f" [1] nil nil)))
    (is (= [1] @caller-returns) "the value is handed up")))

(deftest exited
  (let [caller-returns (atom :before)
        called {:call-depth 0 :body-depth 1 :caller nil :caller-returns caller-returns}]
    (is (= :exit (:kind (@#'recorder/exited called "f" nil))))
    (is (= :before @caller-returns) "a call that succeeded handed up on :return")
    (is (= :exit (:kind (@#'recorder/exited called "f" [{:message "bad"}]))))
    (is (nil? @caller-returns) "a failed call hands nothing up")))

(deftest entry
  (let [recorded (recorder/entry place "f" nil nil)]
    (testing "every event, as data"
      (is (= [[:enter nil] [:args [1]] [:output "a line"] [:return 2] [:exit nil]]
             (->> [[:enter "f"] [:args [1]] [:output "a line"] [:return 2] [:exit "f" nil]]
                  (map recorded)
                  (map (juxt :kind :value))))))
    (testing "each names the function"
      (is (= #{"f"} (set (map (comp :fn recorded) [[:enter "f"] [:args [1]] [:return 2]]))))))
  (testing "the returning: entry holds what the view shows"
    (is (= 2 (:value ((recorder/entry place "f" count nil) [:return [1 1]])))))
  (testing "the recording function leaves out what it chooses; --> and <-- always stay"
    (let [recorded (recorder/entry place "f" nil (record/standard :args? false :return? false :output? false))]
      (is (= [:enter :exit]
             (->> [[:enter "f"] [:args [1]] [:output "a line"] [:return 2] [:exit "f" nil]]
                  (keep recorded)
                  (map :kind)))))))

(deftest hiding-marked
  (testing "marked arguments stay marked, their text hidden from entries made meanwhile"
    (let [seen (atom nil)
          run (fn [args]
                (reset! seen {:args args :log (:value (entry/make "token hunter2"))}))]
      (@#'recorder/hiding-marked run [(secret/mark "hunter2") 1])
      (is (secret/secret? (first (:args @seen))))
      (is (not (re-find #"hunter2" (:log @seen))))))
  (testing "nothing marked: run gets the arguments as they are"
    (is (= [1 2] (@#'recorder/hiding-marked identity [1 2])))))

(deftest around
  (let [seen (fn [run-around] (run-around (fn [args] [args entry/*depth* entry/*caller*]) [(secret/mark "pw")]))]
    (testing "nested calls start at the body depth, under this function; arguments stay marked"
      (let [[args depth caller] (seen (recorder/around place "f"))]
        (is (secret/secret? (first args)))
        (is (= [3 "f"] [depth caller]))))
    (testing "nested traced calls leave their values in the call's atom"
      (is (identical? (:returned-inside place)
                      ((recorder/around place "f")
                       (fn [_] recorder/*nested-return*)
                       []))))))

(deftest result
  (let [grab (fn [value] (bucket/grab value))
        returned (bucket/grab 1 :logs [{:depth 0 :value "own"}])]
    (is (= returned (recorder/result grab returned)) "a bucket is kept, with its logs")
    (is (= 2 (:value (recorder/result grab 2))))))
