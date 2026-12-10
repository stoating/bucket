(ns util.output-test
  (:require [clojure.test :refer [deftest is testing]]
            [util.output :as output]))

(deftest file-args
  (testing "only the file options that were given, as keyword arguments"
    (is (= {:dir "out" :timestamp? false}
           (apply hash-map (output/file-args {:dir "out" :timestamp? false :out :both :name nil}))))
    (is (empty? (output/file-args {})))))

(deftest emit!
  (let [calls (atom [])
        emit (fn [out]
               (reset! calls [])
               (output/emit! out
                             (fn [] (swap! calls conj :stdout) :s)
                             (fn [] (swap! calls conj :file) :f)))]
    (is (nil? (emit :none)))
    (is (= [] @calls))
    (is (= :s (emit :stdout)))
    (is (= [:stdout] @calls))
    (is (= :f (emit :file)))
    (is (= [:file] @calls))
    (is (= :f (emit :both)))
    (is (= [:stdout :file] @calls) "stdout first, then the file")))
