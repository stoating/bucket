(ns monad.error-test
  (:require [bucket.core.monad :as bm]
            [clojure.test :refer [deftest is testing]]
            [monad :as m]
            [monad.error :as error]
            [monad.instances :refer [either logged writer-monad]]))

(defn- check-error-laws
  "Check the MonadError laws for instance `mon` with `same?` as equality."
  [mon same? a e f handler]
  (is (same? (error/throw-error mon e) (m/bind mon (error/throw-error mon e) f)) "throw short-circuits bind")
  (is (same? (handler e) (error/catch-error mon (error/throw-error mon e) handler)) "catch a throw")
  (is (same? (m/pure mon a) (error/catch-error mon (m/pure mon a) handler)) "catch a success"))

(deftest error-laws
  (testing "Either"
    (check-error-laws either = 1 :bad (fn [x] [:right (inc x)]) (fn [e] [:right e])))

  (testing "Logged"
    (check-error-laws logged = 1 :bad (fn [x] {:value (inc x) :logs [:f]}) (fn [e] {:value e :logs [:h]})))

  (testing "Bucket (equal up to :id)"
    (let [same? (fn [x y] (= (dissoc x :id) (dissoc y :id)))
          f (fn [x] (m/pure bm/instance (inc x)))
          handler (fn [errors] (m/pure bm/instance (count errors)))]
      (check-error-laws bm/instance same? 1 [{:message "bad"}] f handler))))

(deftest can-fail?
  (is (true? (error/can-fail? either)))
  (is (true? (error/can-fail? bm/instance)))
  (is (false? (error/can-fail? writer-monad))))
