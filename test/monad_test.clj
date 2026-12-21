(ns monad-test
  "Tests of monad, one deftest per function: the standard calls first, then
   the edge cases. Checked on a small Maybe instance (nil is Nothing,
   [:just x] is Just x) and, for the laws, on the bare Bucket instance."
  (:require [bucket.core.type :as type]
            [bucket.monad :as bm]
            [clojure.test :refer [deftest is testing]]
            [monad :as m]))

(def maybe
  (reify m/Monad
    (pure [_ v] [:just v])
    (bind [_ mv f] (when mv (f (second mv))))))

(defn- safe-div
  "A Kleisli arrow on Maybe: n divided by `d`, Nothing when `d` is zero."
  [d]
  (fn [n] (if (zero? d) nil [:just (/ n d)])))

(defn- check-laws
  "Check the monad laws for instance `mon` with `same?` as equality."
  [mon same? a f g]
  (is (same? (f a) (m/bind mon (m/pure mon a) f)) "left identity")
  (let [mv (m/pure mon a)]
    (is (same? mv (m/bind mon mv (fn [x] (m/pure mon x)))) "right identity")
    (is (same? (m/bind mon (m/bind mon mv f) g)
               (m/bind mon mv (fn [x] (m/bind mon (f x) g))))
        "associativity")))

(deftest pure
  (testing "standard: wraps a plain value"
    (is (= [:just 3] (m/pure maybe 3))))
  (testing "edge: wrapping nil is still Just, not Nothing"
    (is (= [:just nil] (m/pure maybe nil)))))

(deftest bind
  (testing "standard: feeds the value to the arrow"
    (is (= [:just 5] (m/bind maybe [:just 10] (safe-div 2)))))
  (testing "standard: the arrow's failure is the result"
    (is (nil? (m/bind maybe [:just 10] (safe-div 0)))))
  (testing "edge: a failed value never calls the arrow"
    (let [called? (atom false)]
      (is (nil? (m/bind maybe nil (fn [x] (reset! called? true) [:just x]))))
      (is (false? @called?)))))

(deftest laws
  (testing "standard: Maybe satisfies them, on success and on failure"
    (check-laws maybe = 10 (safe-div 2) (safe-div 5))
    (check-laws maybe = 10 (safe-div 0) (safe-div 5)))
  (testing "standard: the bare Bucket instance satisfies them (equal up to :id, which pure makes fresh)"
    (let [same? (fn [x y] (= (dissoc x :id) (dissoc y :id)))
          f (fn [x] (m/pure bm/instance (* x 2)))
          g (fn [x] (type/make "test" {:value x :errors ["boom"]}))]
      (check-laws bm/instance same? 21 f g)
      (check-laws bm/instance same? 21 g f))))

(deftest fmap
  (testing "standard: applies a plain function inside"
    (is (= [:just 11] (m/fmap maybe inc [:just 10]))))
  (testing "edge: a failed value stays failed and the function isn't called"
    (is (nil? (m/fmap maybe (fn [_] (throw (ex-info "never called" {}))) nil)))))

(deftest join
  (testing "standard: flattens one level"
    (is (= [:just 3] (m/join maybe [:just [:just 3]]))))
  (testing "edge: only one level is removed"
    (is (= [:just [:just 3]] (m/join maybe [:just [:just [:just 3]]]))))
  (testing "edge: an inner failure is the result"
    (is (nil? (m/join maybe [:just nil])))))

(deftest >=>
  (testing "standard: composes two arrows left to right"
    (is (= [:just 5/2] ((m/>=> maybe (safe-div 2) (safe-div 2)) 10))))
  (testing "edge: the second arrow isn't called once the first fails"
    (let [called? (atom false)
          g (fn [x] (reset! called? true) [:just x])]
      (is (nil? ((m/>=> maybe (safe-div 0) g) 10)))
      (is (false? @called?)))))

(deftest arr
  (testing "standard: a plain function of any number of arguments as an arrow"
    (is (= [:just 3] ((m/arr maybe +) 1 2))))
  (testing "standard: composing arrows composes the functions"
    (let [f inc
          g (fn [x] (* 2 x))]
      (is (= ((m/arr maybe (comp g f)) 5)
             ((m/>=> maybe (m/arr maybe f) (m/arr maybe g)) 5)))))
  (testing "edge: no arguments"
    (is (= [:just 0] ((m/arr maybe +)))))
  (testing "edge: an exception in the function is not caught (arr can't fail)"
    (is (thrown? ArithmeticException ((m/arr maybe /) 1 0)))))

(deftest conj-m
  (testing "standard: binds the vector, then conjs the value of (f x)"
    (is (= [:just [1 2]] (@#'m/conj-m maybe (fn [x] [:just (inc x)]) [:just [1]] 1))))
  (testing "edge: f isn't called when the vector is Nothing"
    (let [called? (atom false)]
      (is (nil? (@#'m/conj-m maybe (fn [x] (reset! called? true) [:just x]) nil 1)))
      (is (false? @called?)))))

(deftest map-m
  (testing "standard: calls f on each item and collects the values in order"
    (is (= [:just [5 2]] (m/map-m maybe (fn [d] ((safe-div d) 10)) [2 5]))))
  (testing "standard: one failure fails the whole"
    (is (nil? (m/map-m maybe (fn [d] ((safe-div d) 10)) [2 0 5]))))
  (testing "edge: f isn't called on the items after the failure"
    (let [seen (atom [])
          step (fn [d]
                 (swap! seen conj d)
                 ((safe-div d) 10))]
      (is (nil? (m/map-m maybe step [2 0 5])))
      (is (= [2 0] @seen) "5 comes after the failure, so step never sees it")))
  (testing "edge: no items is an empty vector"
    (is (= [:just []] (m/map-m maybe (safe-div 1) []))))
  (testing "edge: any seqable (a lazy seq, a set) is accepted, and the result is a vector"
    (is (= [:just [1 2 3]] (m/map-m maybe (safe-div 1) (map inc (range 3)))))
    (is (= [:just [7]] (m/map-m maybe (safe-div 1) #{7})))))

(deftest sequence-m
  (testing "standard: many monadic values into one holding a vector"
    (is (= [:just [1 2 3]] (m/sequence-m maybe [[:just 1] [:just 2] [:just 3]]))))
  (testing "standard: one failure fails the whole"
    (is (nil? (m/sequence-m maybe [[:just 1] nil [:just 3]]))))
  (testing "edge: none is an empty vector"
    (is (= [:just []] (m/sequence-m maybe [])))))

(deftest lift
  (testing "standard: a plain function over monadic arguments"
    (is (= [:just 6] ((m/lift maybe +) [:just 1] [:just 2] [:just 3]))))
  (testing "standard: one failed argument fails the call, and the function isn't called"
    (is (nil? ((m/lift maybe (fn [& _] (throw (ex-info "never called" {})))) [:just 1] nil))))
  (testing "edge: no arguments calls the function with none"
    (is (= [:just 0] ((m/lift maybe +))))))
