(ns bucket.log.entry-test
  "Helpers in bucket.log.entry."
  (:require [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [clojure.test :refer [deftest is testing]]))

(deftest exit-message
  (is (= "<-- f" (entry/exit-message "f" nil false)) "at the top: nothing to return to")
  (is (= "<-- g (f)" (entry/exit-message "g" "f" false)) "names the function returned to")
  (is (= "<-- f (threw)" (entry/exit-message "f" nil true)))
  (is (= "<-- g (f, threw)" (entry/exit-message "g" "f" true))))

(deftest make-options-test
  (testing "the message comes first; options follow in any order"
    (let [entry (entry/make "Order test" :indent 1 :level :critical)]
      (is (= ["Order test" :critical 1] ((juxt :value :level :indent) entry)))))
  (testing "defaults: :info level, indent 0"
    (is (= [:info 0] ((juxt :level :indent) (entry/make "m")))))
  (testing "unknown options throw, so a value/level mix-up is caught"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log-entry/make: unknown option :info"
                          (entry/make "m" :info 0)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"log-entry/make: options must come in key/value pairs, got 3 arguments: <value> :level :info"
                          (entry/make :value "m" :level :info))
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
