(ns bucket.wrap.capture-test
  "Tests of bucket.wrap.capture, printed output line by line, one deftest
   per function: the standard calls first, then the edge cases."
  (:require [bucket.wrap.capture :as capture]
            [clojure.test :refer [deftest is testing]]))

(defn- lines-of
  "The lines `print!` writes to a line-writer, closed after."
  [print!]
  (let [lines (atom [])
        w (capture/line-writer (fn [line] (swap! lines conj line)))]
    (binding [*out* w] (print!))
    (.close ^java.io.Writer w)
    @lines))

(deftest written-text
  (let [written-text @#'capture/written-text]
    (testing "standard: a string, a char code, a char array"
      (is (= "abc" (written-text "abc")))
      (is (= "a" (written-text (int \a))))
      (is (= "abc" (written-text (char-array "abc")))))
    (testing "edge: a slice of a string or a char array"
      (is (= "bc" (written-text "abcd" 1 2)))
      (is (= "bc" (written-text (char-array "abcd") 1 2))))))

(deftest line-writer
  (testing "standard: one call per line"
    (is (= ["a" "b"] (lines-of (fn [] (println "a") (println "b"))))))
  (testing "standard: lines written in pieces"
    (is (= ["one two"] (lines-of (fn [] (print "one ") (print "two") (newline))))))
  (testing "edge: closing hands on the last, unfinished line"
    (is (= ["a" "tail"] (lines-of (fn [] (println "a") (print "tail"))))))
  (testing "edge: blank lines are lines too; nothing printed, none"
    (is (= ["" "x"] (lines-of (fn [] (println) (println "x")))))
    (is (= [] (lines-of (fn [] nil))))))

(deftest call-capturing
  (testing "standard: *out* bound to the writer while the thunk runs"
    (let [lines (atom [])
          w (capture/line-writer (fn [line] (swap! lines conj line)))]
      (is (= :done (capture/call-capturing (fn [] (println "hi") :done) w)))
      (is (= ["hi"] @lines))))
  (testing "edge: no writer: *out* as it was"
    (is (= "hi\n" (with-out-str (capture/call-capturing (fn [] (println "hi")) nil))))))
