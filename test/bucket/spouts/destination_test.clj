(ns bucket.spouts.destination-test
  "Tests of bucket.spouts.destination, spill's options, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.spouts.destination :as destination]
            [clojure.test :refer [deftest is testing]]))

(deftest default-parts
  (testing "standard: the logs, errors and value"
    (is (= [:logs :errors :value] destination/default-parts))))

(deftest destination
  (testing "standard: the defaults, or a vector of parts, or a map over the defaults"
    (is (= {:parts [:logs :errors :value] :format :text} (destination/destination :stdout nil)))
    (is (= {:parts [:value] :format :text} (destination/destination :stdout [:value])))
    (is (= {:parts [:logs :errors :value] :format :ecs} (destination/destination :stdout {:format :ecs}))))
  (testing "standard: no files by default, JSON lines, the standard path"
    (is (= [] (:parts (destination/destination :file nil))))
    (is (= :json-lines (:format (destination/destination :file nil))))
    (is (fn? (:path (destination/destination :file nil)))))
  (testing "edge: an empty vector is no parts"
    (is (= [] (:parts (destination/destination :stdout []))))))

(deftest listed?
  (testing "standard: the part is in the destination's parts"
    (is (true? (destination/listed? {:parts [:logs]} :logs))))
  (testing "edge: not listed is nil"
    (is (nil? (destination/listed? {:parts [:logs]} :value)))
    (is (nil? (destination/listed? {:parts []} :value)))))

(deftest part-order
  (testing "standard: the fixed parts, the bucket's other keys sorted, then :bucket and :traces"
    (is (= [:id :name :logs :meta :errors :value :alpha :zeta :bucket :traces]
           (destination/part-order (assoc (bucket/grab 1) :zeta 1 :alpha 2)))))
  (testing "edge: a bucket without a name still has the :name part"
    (is (some #{:name} (destination/part-order (bucket/grab 1))))))

(deftest check-destination!
  (let [check @#'destination/check-destination!
        job (bucket/grab 1)]
    (testing "standard: a vector of parts or a map passes"
      (is (nil? (check job :stdout [:logs])))
      (is (nil? (check job :file {:parts [:logs] :format :ecs}))))
    (testing "edge: unknown keys, parts and formats throw"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill :stdout: unknown option :path" (check job :stdout {:path identity})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :stdout :valeu" (check job :stdout [:valeu])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :format :xml" (check job :file {:format :xml}))))
    (testing "edge: a single part, a map of parts, a path that isn't a function"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :file must be a vector of parts" (check job :file :logs)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a vector of parts" (check job :file {:parts {:logs true}})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :file :path must be a path function" (check job :file {:path "logs"}))))))

(deftest check-spill-opts!
  (let [job (bucket/grab 1)]
    (testing "standard: valid options are returned"
      (is (= {:stdout [:logs]} (destination/check-spill-opts! job {:stdout [:logs]})))
      (is (= {:error-exit 1} (destination/check-spill-opts! job {:error-exit 1}))))
    (testing "edge: unknown options suggest the right one"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :stdout" (destination/check-spill-opts! job {:stdot []})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :out" (destination/check-spill-opts! job {:out :stdout}))))
    (testing "edge: functions and the exit status are checked"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :log-fn must be a function of the log entries"
                            (destination/check-spill-opts! job {:log-fn "x"})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :error-fn must be a function of the error entries"
                            (destination/check-spill-opts! job {:error-fn "x"})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :error-exit must be an exit status from 0 to 255"
                            (destination/check-spill-opts! job {:error-exit :fail}))))))

(deftest nil-value-error
  (testing "standard: says what to pass instead, and carries the bucket's id"
    (let [job (bucket/grab nil)
          e (destination/nil-value-error job)]
      (is (re-find #"Pass :throw-on-nil\? false" (ex-message e)))
      (is (= (:id job) (:id (ex-data e)))))))
