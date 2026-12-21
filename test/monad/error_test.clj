(ns monad.error-test
  "Tests of monad.error, one deftest per function: the standard calls first,
   then the edge cases. Run on the small monads of monad.instances and on
   the Bucket instance."
  (:require [bucket.monad :as bm]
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

(deftest laws
  (testing "standard: Either"
    (check-error-laws either = 1 :bad (fn [x] [:right (inc x)]) (fn [e] [:right e])))
  (testing "standard: Logged"
    (check-error-laws logged = 1 :bad (fn [x] {:value (inc x) :logs [:f]}) (fn [e] {:value e :logs [:h]})))
  (testing "standard: Bucket (equal up to :id)"
    (let [same? (fn [x y] (= (dissoc x :id) (dissoc y :id)))
          f (fn [x] (m/pure bm/instance (inc x)))
          handler (fn [errors] (m/pure bm/instance (count errors)))]
      (check-error-laws bm/instance same? 1 [{:message "bad"}] f handler))))

(deftest throw-error
  (testing "standard: a failed value carrying the error"
    (is (= [:left :bad] (error/throw-error either :bad))))
  (testing "edge: the error can be any value, nil included"
    (is (= [:left nil] (error/throw-error either nil)))))

(deftest catch-error
  (testing "standard: the handler gets the error and makes the result"
    (is (= [:right "caught :bad"] (error/catch-error either [:left :bad] (fn [e] [:right (str "caught " e)])))))
  (testing "standard: a success is left alone, the handler isn't called"
    (is (= [:right 1] (error/catch-error either [:right 1] (fn [_] (throw (ex-info "never called" {})))))))
  (testing "edge: the handler may fail again"
    (is (= [:left :worse] (error/catch-error either [:left :bad] (fn [_] [:left :worse])))))
  (testing "edge: in Logged, the failure's logs come before the handler's"
    (is (= {:value :bad :logs [:a :h]}
           (error/catch-error logged {:error :bad :logs [:a]} (fn [e] {:value e :logs [:h]}))))))

(deftest can-fail?
  (testing "standard: true for instances implementing MonadError"
    (is (true? (error/can-fail? either)))
    (is (true? (error/can-fail? bm/instance))))
  (testing "standard: false for the others"
    (is (false? (error/can-fail? writer-monad)))))

(deftest attempt
  (testing "standard: [value nil], or [nil exception]"
    (is (= [3 nil] (error/attempt (fn [] 3))))
    (is (= "boom" (ex-message (second (error/attempt (fn [] (throw (ex-info "boom" {})))))))))
  (testing "edge: Errors are not caught"
    (is (thrown? AssertionError (error/attempt (fn [] (assert false)))))))

(deftest attempting
  (testing "standard: a plain function as an arrow that fails instead of throwing"
    (is (= [:right 3] ((error/attempting either +) 1 2)))
    (let [[side failure] ((error/attempting either (fn [] (throw (ex-info "boom" {})))))]
      (is (= :left side))
      (is (= "boom" (ex-message failure)))))
  (testing "standard: on buckets, a failed bucket with the exception as a thrown error"
    (let [failed ((error/attempting (bm/monad-with {}) (fn [] (throw (ex-info "boom" {})))))]
      (is (= [:thrown "boom"] ((juxt :kind :message) (first (:errors failed)))))))
  (testing "edge: attempt decides what is caught"
    (is (thrown? AssertionError ((error/attempting either (fn [] (assert false))))))
    (is (= :left (first ((error/attempting either (fn [] (assert false))
                                           (fn [thunk] (try [(thunk) nil] (catch Throwable t [nil t])))))))))
  (testing "edge: a nil result is a success"
    (is (= [:right nil] ((error/attempting either (constantly nil)))))))
