(ns bucket.export.otel.encoding-test
  "Tests of bucket.export.otel.encoding, what OTLP logs and traces share,
   one deftest per var: the standard calls first, then the edge cases."
  (:require [bucket.export.otel.encoding :as encoding]
            [clojure.test :refer [deftest is testing]]))

(deftest service-name
  (testing "standard: OpenTelemetry's name for an unnamed service"
    (is (= "unknown_service" @#'encoding/service-name))))

(deftest nanos
  (testing "standard: millis as nanoseconds, in a string"
    (is (= "123000000" (encoding/nanos 123))))
  (testing "edge: past 2^53 nanoseconds, no precision lost"
    (is (= "1797866969547000000" (encoding/nanos 1797866969547)))))

(deftest attribute
  (testing "standard: strings, and integers as strings"
    (is (= {:key "k" :value {:stringValue "v"}} (encoding/attribute "k" "v")))
    (is (= {:key "k" :value {:intValue "4"}} (encoding/attribute "k" 4))))
  (testing "edge: nil is none; anything else as text"
    (is (nil? (encoding/attribute "k" nil)))
    (is (= {:key "k" :value {:stringValue "1.5"}} (encoding/attribute "k" 1.5)))
    (is (= {:key "k" :value {:stringValue "false"}} (encoding/attribute "k" false)))))

(deftest attributes
  (testing "standard: the pairs with values"
    (is (= [{:key "a" :value {:stringValue "1"}}] (encoding/attributes [["a" "1"] ["b" nil]]))))
  (testing "edge: none"
    (is (= [] (encoding/attributes [])))))

(deftest resource
  (testing "standard: the service name"
    (is (= {:attributes [{:key "service.name" :value {:stringValue "unknown_service"}}]} encoding/resource))))

(deftest scope
  (testing "standard: bucket"
    (is (= {:name "bucket"} encoding/scope))))
