(ns bucket.core.monad.pure-test
  (:require [clojure.test :refer [deftest is testing]]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

(deftest pure-wraps
  (testing "simple values wrapped"
    (let [monad-one (monad/pure 42)
          monad-two (monad/pure "hello")]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 42
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value "hello"
              :errors []
              :logs []}
             monad-two)
          "pure wraps values in monad structure")))

  (testing "value with logs"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "ok"}
          monad-one (monad/pure {:a 1} :logs [l])]
      (is (= {:id (:id monad-one)
              :meta {}
              :value {:a 1}
              :errors []
              :logs [l]}
             monad-one)
          "pure includes logs when provided")))

  (testing "explicit error bucket"
    (let [ex (ex-info "boom" {:k :v})
          l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :error :value "failed"}
          monad-one (monad/pure nil :logs [l] :errors [{:exception ex :message (ex-message ex)} {:message "ctx"}])]
      (is (= {:id (:id monad-one)
              :meta {}
              :value nil
              :errors [{:kind :reported :exception ex :message (ex-message ex)} {:kind :reported :message "ctx"}]
              :logs [l]}
             monad-one)
          "pure can create error buckets with explicit error parameter"))))
