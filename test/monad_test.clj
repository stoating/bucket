(ns monad-test
  "The generic operations in `monad`, checked on a small Maybe instance and on
   the bare Bucket instance."
  (:require [bucket.core.monad :as bm]
            [bucket.core.type :as type]
            [clojure.test :refer [deftest is testing]]
            [monad :as m]))

;; Maybe: nil is Nothing, [:just x] is Just x
(def maybe
  (reify m/Monad
    (pure [_ v] [:just v])
    (bind [_ mv f] (when mv (f (second mv))))))

(defn- safe-div [d] (fn [n] (if (zero? d) nil [:just (/ n d)])))

(deftest maybe-instance
  (testing "bind and pure"
    (is (= [:just 5] (m/bind maybe [:just 10] (safe-div 2))))
    (is (nil? (m/bind maybe [:just 10] (safe-div 0))))
    (is (nil? (m/bind maybe nil (safe-div 2)))))

  (testing "derived operations"
    (is (= [:just 11] (m/fmap maybe inc [:just 10])))
    (is (= [:just 3] (m/join maybe [:just [:just 3]])))
    (is (= [:just 5/2] ((m/>=> maybe (safe-div 2) (safe-div 2)) 10)))
    (is (= [:just [1 2 3]] (m/sequence-m maybe [[:just 1] [:just 2] [:just 3]])))
    (is (nil? (m/sequence-m maybe [[:just 1] nil [:just 3]])))
    (is (= [:just []] (m/sequence-m maybe [])))
    (is (= [:just [5 2]] (m/map-m maybe (fn [d] ((safe-div d) 10)) [2 5])))
    (is (= [:just 6] ((m/lift maybe +) [:just 1] [:just 2] [:just 3])))
    (is (nil? ((m/lift maybe +) [:just 1] nil)))))

(deftest conj-m
  (testing "binds the vector, then conjs the value of (f x)"
    (is (= [:just [1 2]] (@#'m/conj-m maybe (fn [x] [:just (inc x)]) [:just [1]] 1))))
  (testing "f isn't called when the vector is Nothing"
    (let [called? (atom false)]
      (is (nil? (@#'m/conj-m maybe (fn [x] (reset! called? true) [:just x]) nil 1)))
      (is (false? @called?)))))

(deftest map-m-stops-at-the-first-failure
  (let [seen (atom [])
        step (fn [d]
               (swap! seen conj d)
               ((safe-div d) 10))]
    (is (nil? (m/map-m maybe step [2 0 5])))
    (is (= [2 0] @seen) "5 comes after the failure, so step never sees it")))

(defn- check-laws
  "Check the monad laws for instance `mon` with `same?` as equality."
  [mon same? a f g]
  (is (same? (f a) (m/bind mon (m/pure mon a) f)) "left identity")
  (let [mv (m/pure mon a)]
    (is (same? mv (m/bind mon mv (fn [x] (m/pure mon x)))) "right identity")
    (is (same? (m/bind mon (m/bind mon mv f) g)
               (m/bind mon mv (fn [x] (m/bind mon (f x) g))))
        "associativity")))

(deftest laws
  (testing "Maybe"
    (check-laws maybe = 10 (safe-div 2) (safe-div 5))
    (check-laws maybe = 10 (safe-div 0) (safe-div 5)))

  (testing "Bucket (equal up to :id, which pure makes fresh)"
    (let [same? (fn [x y] (= (dissoc x :id) (dissoc y :id)))
          f (fn [x] (m/pure bm/instance (* x 2)))
          g (fn [x] (type/make "test" {:value x :errors ["boom"]}))]
      (check-laws bm/instance same? 21 f g)
      (check-laws bm/instance same? 21 g f))))

(deftest arr
  (testing "a plain function as a Kleisli arrow"
    (is (= [:just 3] ((m/arr maybe +) 1 2))))
  (testing "composing arrows composes the functions"
    (let [f inc
          g (fn [x] (* 2 x))]
      (is (= ((m/arr maybe (comp g f)) 5)
             ((m/>=> maybe (m/arr maybe f) (m/arr maybe g)) 5))))))
