(ns bucket.log.entry-test
  "Helpers in bucket.log.entry."
  (:require [bucket.log.entry :as entry]
            [clojure.test :refer [deftest is]]))

(deftest exit-message
  (is (= "<-- f" (entry/exit-message "f" nil false)) "at the top: nothing to return to")
  (is (= "<-- g (f)" (entry/exit-message "g" "f" false)) "names the function returned to")
  (is (= "<-- f (threw)" (entry/exit-message "f" nil true)))
  (is (= "<-- g (f, threw)" (entry/exit-message "g" "f" true))))
