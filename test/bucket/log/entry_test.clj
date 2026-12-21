(ns bucket.log.entry-test
  "Tests of bucket.log.entry, making log entries and appending them, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(defn- at-depth
  "An :info entry at `depth`, with more keys from `m`."
  ([depth] (at-depth depth {}))
  ([depth m] (merge {:depth depth :time 0 :level :info :value nil} m)))

(deftest exit-message
  (testing "standard: names the function returned to"
    (is (= "<-- g (f)" (entry/exit-message "g" "f" false))))
  (testing "standard: at the top there is nothing to return to"
    (is (= "<-- f" (entry/exit-message "f" nil false))))
  (testing "edge: a call that threw"
    (is (= "<-- f (threw)" (entry/exit-message "f" nil true)))
    (is (= "<-- g (f, threw)" (entry/exit-message "g" "f" true)))))

(deftest opens-call?
  (testing "standard: the --> line of a traced call"
    (is (true? (@#'entry/opens-call? (at-depth 0 {:call {:event :enter :fn "f"}})))))
  (testing "edge: its <-- line, and a plain entry"
    (is (false? (@#'entry/opens-call? (at-depth 0 {:call {:event :exit :fn "f"}}))))
    (is (false? (@#'entry/opens-call? (at-depth 0))))))

(deftest next-depth
  (testing "standard: the last entry's depth"
    (is (= 2 (entry/next-depth [(at-depth 0) (at-depth 2)]))))
  (testing "standard: one deeper after a --> line: the call's body"
    (is (= 3 (entry/next-depth [(at-depth 2 {:call {:event :enter :fn "f"}})]))))
  (testing "standard: back at the call's depth after its <-- line"
    (is (= 2 (entry/next-depth [(at-depth 2 {:call {:event :enter :fn "f"}})
                                (at-depth 3)
                                (at-depth 2 {:call {:event :exit :fn "f"}})]))))
  (testing "edge: no entries: *depth*"
    (is (= 0 (entry/next-depth [])))
    (binding [entry/*depth* 4]
      (is (= 4 (entry/next-depth [])))))
  (testing "edge: an entry without :depth (not one bucket makes) counts as 0"
    (is (= 0 (misusing (fn [] (entry/next-depth [{:value "x"}])))))))

(deftest call-marker
  (testing "standard: the event and the function"
    (is (= {:event :enter :fn "f"} (entry/call-marker :enter "f"))))
  (testing "standard: an exit with the error it threw"
    (is (= {:event :exit :fn "f" :error "boom"} (entry/call-marker :exit "f" "boom"))))
  (testing "edge: a nil error is left out"
    (is (= {:event :exit :fn "f"} (entry/call-marker :exit "f" nil)))))

(deftest check-options!
  (testing "standard: valid options are returned"
    (is (= {:level :warning :depth 2 :check-secrets? :lenient}
           (entry/check-options! "log/log" {:level :warning :depth 2 :check-secrets? :lenient}))))
  (testing "edge: an unknown level, a negative depth, another :check-secrets? throw"
    (is (thrown? clojure.lang.ExceptionInfo (entry/check-options! "log/log" {:level :loud})))
    (is (thrown? clojure.lang.ExceptionInfo (entry/check-options! "log/log" {:depth -1})))
    (is (thrown? clojure.lang.ExceptionInfo (entry/check-options! "log/log" {:check-secrets? "yes"})))))

(deftest set-keys
  (testing "standard: only the keys asked for whose values are set"
    (is (= {:kind :exit :caller "g"}
           (@#'entry/set-keys {:kind :exit :caller "g" :threw? false :passed? nil :other 1}
                              entry/recorded-keys)))))

(deftest hide-revealed
  (testing "standard: nothing revealed, nothing changed"
    (is (= "token hunter2" (@#'entry/hide-revealed "token hunter2"))))
  (testing "standard: a revealed secret is hidden"
    (binding [secret/*revealed* #{"hunter2"}]
      (is (not (re-find #"hunter2" (@#'entry/hide-revealed "token hunter2"))))))
  (testing "edge: only strings are scrubbed"
    (binding [secret/*revealed* #{"hunter2"}]
      (is (= 3 (@#'entry/hide-revealed 3)))
      (is (= {:p "hunter2"} (@#'entry/hide-revealed {:p "hunter2"}))))))

(deftest make
  (testing "standard: the message comes first; options follow in any order"
    (let [made (entry/make "Order test" :depth 1 :level :critical)]
      (is (= ["Order test" :critical 1] ((juxt :value :level :depth) made)))
      (is (int? (:time made)) "the time in epoch millis")))
  (testing "standard: defaults: :info level, depth 0"
    (is (= [:info 0] ((juxt :level :depth) (entry/make "m")))))
  (testing "edge: options given as nil take the defaults"
    (is (= [:info 0] ((juxt :level :depth) (entry/make "m" :level nil :depth nil)))))
  (testing "edge: the message can be any value"
    (is (= {:a 1} (:value (entry/make {:a 1})))))
  (testing "edge: unknown options throw, so a value/level mix-up is caught"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log-entry/make: unknown option :info"
                          (misusing (fn [] (entry/make "m" :info 0)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"log-entry/make: options must come in key/value pairs, got 3 arguments: <value> :level :info"
                          (misusing (fn [] (entry/make :value "m" :level :info)))))))

(deftest logs-of
  (testing "standard: a log vector, or a bucket's"
    (is (= [(at-depth 0)] (entry/logs-of [(at-depth 0)])))
    (is (= [] (entry/logs-of (bucket/grab 1)))))
  (testing "edge: nil and a list give a vector"
    (is (= [] (entry/logs-of nil)))
    (is (vector? (entry/logs-of (list (at-depth 0)))))))

(deftest append
  (testing "standard: appends an :info entry to a log vector"
    (let [[logged] (entry/append [] {:value "hi"})]
      (is (= {:depth 0 :level :info :value "hi"} (dissoc logged :time)))))
  (testing "standard: on a bucket, the bucket with the entry in its :logs"
    (let [appended (entry/append (bucket/grab 1) {:value "hi"})]
      (is (= 1 (:value appended)))
      (is (= ["hi"] (map :value (:logs appended))))))
  (testing "standard: an entry logged after a --> line goes one level in"
    (is (= [0 1] (->> (-> []
                          (entry/append {:value "--> f" :call (entry/call-marker :enter "f")})
                          (entry/append {:value "inside"}))
                      (map :depth)))))
  (testing "edge: the recorded keys that are set are kept, others dropped"
    (let [[logged] (entry/append [] {:value "x" :kind :skip :passed? false :threw? true :level :warning :depth 3})]
      (is (= {:depth 3 :level :warning :value "x" :kind :skip :threw? true} (dissoc logged :time)))))
  (testing "edge: :check-secrets? redacts a likely secret"
    (is (= "* log redacted *" (:value (first (entry/append [] {:value "password=hunter2" :check-secrets? true}))))))
  (testing "edge: :check-secrets? :lenient keeps a word that only contains one"
    (is (= "compass" (:value (first (entry/append [] {:value "compass" :check-secrets? :lenient})))))
    (is (= "password=hunter2" (:value (first (entry/append [] {:value "password=hunter2"}))))))
  (testing "edge: :call is kept; revealed secrets are hidden in its error"
    (binding [secret/*revealed* #{"hunter2"}]
      (let [[logged] (entry/append [] {:value "<-- f" :call (entry/call-marker :exit "f" "bad hunter2")})]
        (is (= :exit (get-in logged [:call :event])))
        (is (not (re-find #"hunter2" (get-in logged [:call :error])))))))
  (testing "edge: :check-secrets? on data redacts only what looks secret, keeping its shape"
    (is (= {:password secret/redacted :user "ann"}
           (:value (first (entry/append [] {:value {:password "pw" :user "ann"} :check-secrets? true})))))
    (is (= {:order 7} (:value (first (entry/append [] {:value {:order 7} :check-secrets? :lenient})))))))
