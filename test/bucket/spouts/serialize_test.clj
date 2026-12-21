(ns bucket.spouts.serialize-test
  "Tests of bucket.spouts.serialize, a bucket as EDN or JSON text, one
   deftest per function: the standard calls first, then the edge cases.
   The front door, serialize-bucket, is tested in extra_test."
  (:require [bucket :as bucket]
            [bucket.error.entry :as entry]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.spouts.serialize :as serialize]
            [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private at (java.time.Instant/parse "2024-01-15T10:30:00Z"))

(deftest error->json
  (let [error->json @#'serialize/error->json]
    (testing "standard: kind and message, the exception as class and stack trace"
      (let [j (error->json (entry/make (ex-info "boom" {})))]
        (is (= {:message "boom" :kind "reported" :exception "clojure.lang.ExceptionInfo"} (dissoc j :stacktrace)))
        (is (str/includes? (:stacktrace j) "boom"))))
    (testing "edge: data printed as EDN text, the origin kept"
      (is (= {:message nil :kind "reported" :data "{:n 1}" :bucket "b"}
             (error->json {:kind :reported :data {:n 1} :bucket "b"}))))))

(deftest prepare-bucket-for-json
  (testing "standard: errors as plain maps, Instant times as text"
    (let [p (serialize/prepare-bucket-for-json (bucket/grab 1 :logs [{:depth 0 :time at :level :info :value "a"}] :errors ["bad"]))]
      (is (= [{:message "bad" :kind "reported"}] (:errors p)))
      (is (= "2024-01-15T10:30:00Z" (:time (first (:logs p)))))))
  (testing "edge: millis stay numbers; secrets redacted"
    (let [p (serialize/prepare-bucket-for-json (bucket/grab (secret/mark "x") :logs (log/log [] "a")))]
      (is (int? (:time (first (:logs p)))))
      (is (= secret/redacted (:value p))))))

(deftest error->edn
  (let [error->edn @#'serialize/error->edn]
    (testing "standard: the exception as a map"
      (let [e (error->edn (entry/make (ex-info "boom" {:n 1})))]
        (is (= {:class "clojure.lang.ExceptionInfo" :message "boom" :data {:n 1}} (dissoc (:exception e) :stacktrace)))))
    (testing "edge: hidden strings stay hidden, and the scrub list is left out"
      (let [e (error->edn (entry/hiding (entry/make (ex-info "pw hunter2" {:pw "hunter2"})) #{"hunter2"}))]
        (is (= "pw <redacted>" (get-in e [:exception :message])))
        (is (= {:pw secret/redacted} (get-in e [:exception :data])))
        (is (not (contains? e ::entry/scrub)))))))

(deftest prepare-bucket-for-edn
  (testing "standard: times as epoch millis"
    (let [p (serialize/prepare-bucket-for-edn (bucket/grab 1 :logs [{:depth 0 :time at :level :info :value "a"}]))]
      (is (= (inst-ms at) (:time (first (:logs p)))))))
  (testing "edge: millis stay as they are"
    (is (= 5 (:time (first (:logs (serialize/prepare-bucket-for-edn (bucket/grab 1 :logs [{:depth 0 :time 5 :level :info :value "a"}]))))))))
  (testing "edge: a java.util.Date time"
    (is (= 7 (:time (first (:logs (serialize/prepare-bucket-for-edn (bucket/grab 1 :logs [{:depth 0 :time (java.util.Date. 7) :level :info :value "a"}]))))))))
  (testing "edge: any integer or inst :time becomes epoch millis"
    (is (= [5 6] (->> (bucket/grab 1 :logs [{:depth 0 :time (int 5) :level :info :value "a"}
                                           {:depth 0 :time (java.util.Date. 6) :level :info :value "b"}])
                      serialize/prepare-bucket-for-edn
                      :logs
                      (map :time))))))

(deftest serialize-to-edn
  (testing "standard: readable back"
    (let [b (bucket/grab {:a 1} :meta {:m 1})]
      (is (= (select-keys b [:id :value :meta]) (select-keys (edn/read-string (serialize/serialize-to-edn b)) [:id :value :meta]))))))

(deftest serialize-to-json
  (testing "standard: valid JSON"
    (is (= {"a" 1} (get (json/parse-string (serialize/serialize-to-json (bucket/grab {:a 1}))) "value")))))
