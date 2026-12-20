(ns bucket.wrap.call-test
  "Helpers in bucket.wrap.call."
  (:require [bucket.core.type :as type]
            [bucket.wrap.call :as call]
            [clojure.test :refer [deftest is]]))

(defn- boom-thunk [] (throw (ex-info "boom" {})))

(deftest traced-options
  (let [options (@#'call/traced-options inc "f" nil nil)]
    (is (= "f" (:name options)))
    (is (= {:kind :enter :fn "f" :value nil :depth 0 :call {:event :enter :fn "f"}}
           ((:entry options) [:enter "f"])))
    (is (false? (:capture-stdout? options)) "the step captures what f prints, not the trace")
    (is (= type/attempt (:attempt options)))
    (is (thrown? clojure.lang.ExceptionInfo
                 ((:attempt (@#'call/traced-options inc "f" nil any?)) boom-thunk)))))
