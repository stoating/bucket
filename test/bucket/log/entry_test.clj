(ns bucket.log.entry-test
  "Helpers in bucket.log.entry."
  (:require [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]))

(deftest exit-message
  (is (= "<-- f" (entry/exit-message "f" nil false)) "at the top: nothing to return to")
  (is (= "<-- g (f)" (entry/exit-message "g" "f" false)) "names the function returned to")
  (is (= "<-- f (threw)" (entry/exit-message "f" nil true)))
  (is (= "<-- g (f, threw)" (entry/exit-message "g" "f" true))))

(deftest make-options-test
  (testing "the message comes first; options follow in any order"
    (let [entry (entry/make "Order test" :depth 1 :level :critical)]
      (is (= ["Order test" :critical 1] ((juxt :value :level :depth) entry)))))
  (testing "defaults: :info level, depth 0"
    (is (= [:info 0] ((juxt :level :depth) (entry/make "m")))))
  (testing "unknown options throw, so a value/level mix-up is caught"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log-entry/make: unknown option :info"
                          (misusing (fn [] (entry/make "m" :info 0)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"log-entry/make: options must come in key/value pairs, got 3 arguments: <value> :level :info"
                          (misusing (fn [] (entry/make :value "m" :level :info))))
        "the old options-only form no longer pairs up")))

(deftest call-marker
  (is (= {:event :enter :fn "f"} (entry/call-marker :enter "f")))
  (is (= {:event :exit :fn "f"} (entry/call-marker :exit "f" nil)))
  (is (= {:event :exit :fn "f" :error "boom"} (entry/call-marker :exit "f" "boom"))))

(deftest hide-revealed
  (is (= "token hunter2" (@#'entry/hide-revealed "token hunter2")))
  (binding [secret/*revealed* #{"hunter2"}]
    (is (not (re-find #"hunter2" (@#'entry/hide-revealed "token hunter2"))))
    (is (= 3 (@#'entry/hide-revealed 3)))))

(deftest append-call
  (testing ":call is kept on the entry; revealed secrets are hidden in its error"
    (binding [secret/*revealed* #{"hunter2"}]
      (let [[logged] (entry/append [] {:value "<-- f" :call (entry/call-marker :exit "f" "bad hunter2")})]
        (is (= :exit (get-in logged [:call :event])))
        (is (not (re-find #"hunter2" (get-in logged [:call :error]))))))))

(defn- at-depth
  "An :info entry at `depth`, with more keys from `m`."
  ([depth] (at-depth depth {}))
  ([depth m] (merge {:depth depth :time 0 :level :info :value nil} m)))

(deftest opens-call?
  (is (true? (@#'entry/opens-call? (at-depth 0 {:call {:event :enter :fn "f"}}))))
  (is (false? (@#'entry/opens-call? (at-depth 0 {:call {:event :exit :fn "f"}}))))
  (is (false? (@#'entry/opens-call? (at-depth 0)))))

(deftest next-depth
  (testing "the last entry's depth"
    (is (= 2 (entry/next-depth [(at-depth 0) (at-depth 2)]))))
  (testing "one deeper after a --> line: the call's body"
    (is (= 3 (entry/next-depth [(at-depth 2 {:call {:event :enter :fn "f"}})]))))
  (testing "back at the call's depth after its <-- line"
    (is (= 2 (entry/next-depth [(at-depth 2 {:call {:event :enter :fn "f"}})
                                (at-depth 3)
                                (at-depth 2 {:call {:event :exit :fn "f"}})]))))
  (testing "no entries: *depth*"
    (is (= 0 (entry/next-depth [])))
    (binding [entry/*depth* 4]
      (is (= 4 (entry/next-depth [])))))
  (testing "an entry without :depth (not one bucket makes) counts as 0"
    (is (= 0 (misusing (fn [] (entry/next-depth [{:value "x"}])))))))

(deftest append-depth
  (testing "an entry logged after a --> line goes one level in"
    (is (= [0 1] (->> (-> []
                          (entry/append {:value "--> f" :call (entry/call-marker :enter "f")})
                          (entry/append {:value "inside"}))
                      (map :depth))))))

(deftest set-keys
  (is (= {:kind :exit :caller "g"}
         (@#'entry/set-keys {:kind :exit :caller "g" :threw? false :passed? nil :other 1}
                            entry/recorded-keys))))
