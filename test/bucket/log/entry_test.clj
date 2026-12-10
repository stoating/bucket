(ns bucket.log.entry-test
  "Helpers in bucket.log.entry."
  (:require [bucket.log.entry :as entry]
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
