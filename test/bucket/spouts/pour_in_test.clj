(ns bucket.spouts.pour-in-test
  "Tests of bucket.spouts.pour-in, the bucket pour-in returns, one deftest
   per function: the standard calls first, then the edge cases. pour-in
   itself is tested in spouts_test."
  (:require [bucket :as bucket]
            [bucket.core.strategy :as strategy]
            [bucket.log :as log]
            [bucket.spouts.pour-in :as pour-in]
            [clojure.test :refer [deftest is testing]]))

(deftest defaults
  (testing "standard: :auto, no snapshot, and the strategies' defaults"
    (is (= :auto (:type pour-in/defaults)))
    (is (false? (:snapshot? pour-in/defaults)))
    (is (= (select-keys pour-in/defaults (keys strategy/defaults)) strategy/defaults))))

(deftest check-snapshot-alone!
  (let [check @#'pour-in/check-snapshot-alone!]
    (testing "standard: either one alone passes"
      (is (= {:snapshot? true} (check {:snapshot? true})))
      (is (= {:meta-fn merge} (check {:meta-fn merge}))))
    (testing "edge: :snapshot? false with :meta-fn is fine"
      (is (= {:snapshot? false :meta-fn merge} (check {:snapshot? false :meta-fn merge}))))
    (testing "edge: both throws"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be combined with :meta-fn"
                            (check {:snapshot? true :meta-fn merge}))))))

(deftest check-pour-in-opts!
  (testing "standard: valid options are returned"
    (is (= {} (pour-in/check-pour-in-opts! {})))
    (is (= {:type :drop :snapshot? true} (pour-in/check-pour-in-opts! {:type :drop :snapshot? true}))))
  (testing "standard: a function is a :type too"
    (is (fn? (:type (pour-in/check-pour-in-opts! {:type -})))))
  (testing "edge: unknown options and values throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"pour-in" (pour-in/check-pour-in-opts! {:typ :drop})))
    (is (thrown? clojure.lang.ExceptionInfo (pour-in/check-pour-in-opts! {:type :pour-twice})))
    (is (thrown? clojure.lang.ExceptionInfo (pour-in/check-pour-in-opts! {:snapshot? "yes"}))))
  (testing "edge: an explicit nil is checked"
    (is (thrown? clojure.lang.ExceptionInfo (pour-in/check-pour-in-opts! {:meta-fn nil})))))

(deftest with-meta-fn
  (let [from (bucket/grab 1 :meta {:a 1})]
    (testing "standard: :snapshot? true becomes the :meta-fn it stands for"
      (let [{:keys [meta-fn]} (pour-in/with-meta-fn {:meta-fn merge :snapshot? true} from)]
        (is (= {:b 2 :previous-buckets [{(:id from) {:a 1}}]} (meta-fn {:a 1} {:b 2})))))
    (testing "edge: without :snapshot? the options are as given"
      (is (= {:meta-fn merge} (pour-in/with-meta-fn {:meta-fn merge} from))))))

(deftest poured
  (let [to (bucket/grab 2 :name "to" :meta {:b 2})
        from (bucket/grab 1 :meta {:a 1} :errors ["bad"])
        strategies {:meta-fn merge :logs-fn log/combine :errors-fn concat}
        result (pour-in/poured to from strategies)]
    (testing "standard: to's identity, both metas and errors, no value yet"
      (is (= [(:id to) "to" {:a 1 :b 2} nil] ((juxt :id :name :meta :value) result)))
      (is (= [(:id from)] (map :bucket (:errors result)))))
    (testing "standard: :name renames it"
      (is (= "renamed" (:name (pour-in/poured to from (assoc strategies :name "renamed"))))))
    (testing "edge: neither named: no :name key"
      (is (not (contains? (pour-in/poured (bucket/grab 1) (bucket/grab 2) strategies) :name))))))

(deftest with-poured-value
  (let [from (bucket/grab 1)
        to (bucket/grab 2)]
    (testing "standard: the values combined"
      (is (= [1 2] (:value (pour-in/with-poured-value (bucket/grab nil) :gather from to)))))
    (testing "edge: a failed result isn't combined"
      (is (nil? (:value (pour-in/with-poured-value (bucket/grab nil :errors ["x"]) :gather from to)))))
    (testing "edge: an exception while combining fails it"
      (is (= [:thrown] (->> (pour-in/with-poured-value (bucket/grab nil) (fn [_ _] (throw (ex-info "boom" {}))) from to)
                            :errors
                            (map :kind)))))))
