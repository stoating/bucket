(ns bucket.spouts.destination-test
  "Helpers in bucket.spouts.destination."
  (:require [bucket :as bucket]
            [bucket.spouts.destination :as destination]
            [clojure.test :refer [deftest is]]))

(deftest destination
  (let [destination @#'destination/destination]
    (is (= {:parts [:logs :errors :value] :format :text} (destination :stdout nil)))
    (is (= {:parts [:value] :format :text} (destination :stdout [:value])))
    (is (= {:parts [:logs :errors :value] :format :ecs} (destination :stdout {:format :ecs})))
    (is (= [] (:parts (destination :file nil))) "no files by default")
    (is (fn? (:path (destination :file nil))))))

(deftest part-order
  (is (= [:id :name :logs :meta :errors :value :alpha :zeta :bucket :traces]
         (@#'destination/part-order (assoc (bucket/grab 1) :zeta 1 :alpha 2)))))

(deftest check-spill-opts!
  (let [check-spill-opts! @#'destination/check-spill-opts!
        job (bucket/grab 1)]
    (is (= {:stdout [:logs]} (check-spill-opts! job {:stdout [:logs]})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :stdout" (check-spill-opts! job {:stdot []})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :out" (check-spill-opts! job {:out :stdout})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :log-fn must be a function of the log entries"
                          (check-spill-opts! job {:log-fn "x"})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :error-fn must be a function of the error entries"
                          (check-spill-opts! job {:error-fn "x"})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :error-exit must be an exit status from 0 to 255"
                          (check-spill-opts! job {:error-exit :fail})))
    (is (= {:error-exit 1} (check-spill-opts! job {:error-exit 1})))))
