(ns bucket.api.check-test
  (:require [bucket :as bucket]
            [bucket.error :as error]
            [clojure.spec.alpha :as s]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(defn- adult? [age] (>= age 18))

(deftest check-accepts
  (testing "a value the predicate accepts leaves the bucket as it was"
    (let [b (bucket/grab 34 :name "age" :meta {:source :form})]
      (is (= b (bucket/check b adult?)))))
  (testing "any truthy result accepts"
    (is (= {:email "a@b"} (:value (bucket/check (bucket/grab {:email "a@b"}) :email))))))

(deftest check-rejects
  (testing "a rejected value fails the bucket with one :invalid entry and a nil value"
    (let [b (bucket/grab 15 :name "age")
          result (bucket/check b adult?)]
      (is (= (assoc b
                    :value nil
                    :errors [{:kind :invalid :message "check failed: bucket.api.check-test/adult?"}])
             result))))
  (testing ":message replaces the default message"
    (is (= [{:kind :invalid :message "must be 18 or older"}]
           (:errors (bucket/check (bucket/grab 15) adult? :message "must be 18 or older")))))
  (testing ":explain's result becomes the entry's :data"
    (is (= [{:kind :invalid :message "check failed: bucket.api.check-test/adult?" :data {:age 15 :min 18}}]
           (:errors (bucket/check (bucket/grab 15) adult? :explain (fn [age] {:age age :min 18}))))))
  (testing ":explain isn't called for a valid value"
    (is (= 34 (:value (bucket/check (bucket/grab 34) adult? :explain (fn [_] (throw (ex-info "called" {})))))))))

(deftest check-on-failed-buckets
  (let [failed (bucket/grab nil :errors ["no form"])]
    (testing "a failed bucket skips the check and logs it"
      (let [result (bucket/check failed adult?)]
        (is (= (:errors failed) (:errors result)))
        (is (= [[:warning "skipped check bucket.api.check-test/adult?: the bucket has 1 error"]]
               (map (juxt :level :value) (:logs result))))))
    (testing "the skip is recorded as a :skip entry naming the check"
      (is (= [[:skip "bucket.api.check-test/adult?"]]
             (map (juxt :kind :fn) (:logs (bucket/check failed adult?))))))))

(deftest check-failures-escape-as-errors
  (testing "a predicate that throws fails the bucket with that exception, :thrown"
    (let [result (bucket/check (bucket/grab "15") adult?)]
      (is (= [:thrown] (map :kind (:errors result))))
      (is (nil? (:value result)))))
  (testing "so does an explainer that throws"
    (is (= ["explain broke"]
           (->> (bucket/check (bucket/grab 15) adult? :explain (fn [_] (throw (ex-info "explain broke" {}))))
                :errors
                (map :message))))))

(deftest check-misuse-throws
  (testing "a predicate that can't be called"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"check: the predicate must be a function of the value, got java.lang.String"
                          (misusing (fn [] (bucket/check (bucket/grab 1) "adult?"))))))
  (testing "bad options"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check: :explain must be a function of the value, got java.lang.String"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :explain "why")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check: :message must be a string, got clojure.lang.Keyword"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :message :too-young)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :log-skip\?"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :log-skip? false)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :message"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :mesage "x")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :message))))))
  (testing "a first argument that isn't a bucket"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check: argument 1 is not a bucket"
                          (misusing (fn [] (bucket/check 15 adult?)))))))

(s/def ::age int?)
(s/def ::name string?)
(s/def ::user (s/keys :req-un [::name ::age]))

(deftest check-with-a-validation-library
  (testing "clojure.spec: s/valid? and s/explain-data"
    (let [result (bucket/check (bucket/grab "15")
                               (partial s/valid? ::age)
                               :message "not an age"
                               :explain (partial s/explain-data ::age))]
      (is (= [:invalid] (map :kind (:errors result))))
      (is (= "not an age" (-> result :errors first :message)))
      (is (= [{:path [] :pred `int? :val "15" :via [::age] :in []}]
             (-> result :errors first :data ::s/problems)))))
  (testing "recover can tell invalid data from a bug"
    (is (= {:name "guest" :age 0}
           (-> (bucket/grab {:name "Cy"})
               (bucket/check (partial s/valid? ::user))
               (bucket/recover (fn [_errors] (bucket/grab {:name "guest" :age 0})) :recover-if error/invalid?)
               :value)))))
