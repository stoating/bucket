(ns bucket.log.secret.reveal-test
  "Helpers in bucket.log.secret.reveal."
  (:require [bucket.log.secret.reveal :as reveal]
            [clojure.test :refer [deftest is]]))

(deftest update-changed-entries
  (let [update-changed-entries @#'reveal/update-changed-entries
        v [1 2 3]]
    (is (identical? v (update-changed-entries v identity)))
    (is (= [1 20 3] (update-changed-entries v (fn [x] (if (= x 2) 20 x)))))
    (is (= {:a 10 :b 2} (update-changed-entries {:a 1 :b 2} (fn [x] (if (= x 1) 10 x)))))))

(deftest rebuild-if-changed
  (let [rebuild-if-changed @#'reveal/rebuild-if-changed
        xs (with-meta '(1 2) {:m 1})]
    (is (identical? xs (rebuild-if-changed xs (vec xs) (fn [items] (apply list items)))))
    (let [ys (rebuild-if-changed xs [1 3] (fn [items] (apply list items)))]
      (is (= '(1 3) ys))
      (is (= {:m 1} (meta ys))))))
