(ns bucket.export.otel.encoding-test
  (:require [bucket.export.otel.encoding :as encoding]
            [clojure.test :refer [deftest is]]))

(deftest nanos
  (is (= "123000000" (encoding/nanos 123))))

(deftest attribute
  (is (= {:key "k" :value {:stringValue "v"}} (encoding/attribute "k" "v")))
  (is (= {:key "k" :value {:intValue "4"}} (encoding/attribute "k" 4)))
  (is (nil? (encoding/attribute "k" nil))))

(deftest attributes
  (is (= [{:key "a" :value {:stringValue "1"}}] (encoding/attributes [["a" "1"] ["b" nil]]))))
