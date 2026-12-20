(ns bucket.wrap.capture-test
  "Helpers in bucket.wrap.capture."
  (:require [bucket.wrap.capture :as capture]
            [clojure.test :refer [deftest is]]))

(deftest written-text
  (let [written-text @#'capture/written-text]
    (is (= "a" (written-text (int \a))) "a char code")
    (is (= "abc" (written-text "abc")))
    (is (= "abc" (written-text (char-array "abc"))))
    (is (= "bc" (written-text "abcd" 1 2)) "a slice of a string")
    (is (= "bc" (written-text (char-array "abcd") 1 2)) "a slice of a char array")))
