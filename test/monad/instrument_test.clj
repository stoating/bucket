(ns monad.instrument-test
  (:require [bucket.core.monad :as bm]
            [clojure.test :refer [deftest is testing]]
            [monad :as m]
            [monad.instances :refer [either logged writer-monad]]
            [monad.instrument :as instrument]))

(defn- boom [& _] (throw (ex-info "boom" {})))

(defn- shout [x]
  (println "shouting" x)
  (str x "!"))


(deftest attempt
  (testing "a value, or the exception thrown"
    (is (= [3 nil] (instrument/attempt (fn [] 3))))
    (let [[value failure] (instrument/attempt boom)]
      (is (nil? value))
      (is (= "boom" (ex-message failure)))))

  (testing "errors propagate"
    (is (thrown? StackOverflowError (instrument/attempt (fn [] (throw (StackOverflowError.)))))))

  (testing "an interrupt sets the thread's interrupt flag again"
    (let [[_ failure] (instrument/attempt (fn [] (throw (InterruptedException.))))
          flag-set? (Thread/interrupted)]
      (is (instance? InterruptedException failure))
      (is flag-set? "the flag was set (reading it clears it again)"))))

(deftest run-plainly
  (is (= [3 nil] (@#'instrument/run-plainly (fn [] 3))))
  (is (thrown? clojure.lang.ExceptionInfo (@#'instrument/run-plainly boom))))

(deftest attempt-for
  (is (= instrument/attempt (@#'instrument/attempt-for either instrument/attempt)))
  (is (= @#'instrument/run-plainly (@#'instrument/attempt-for writer-monad instrument/attempt))))

(deftest outcome-in
  (is (= [:right 3] (@#'instrument/outcome-in either [3 nil])))
  (is (= [:left :bad] (@#'instrument/outcome-in either [nil :bad]))))

(deftest instrument
  (testing "the result in the monad"
    (is (= [:right 3] ((instrument/instrument either +) 1 2)))
    (is (= [3 []] ((instrument/instrument writer-monad +) 1 2))))

  (testing "with MonadError, an exception becomes a failure"
    (let [[side failure] ((instrument/instrument either boom) 1)]
      (is (= :left side))
      (is (= "boom" (ex-message failure)))))

  (testing "without MonadError, exceptions propagate"
    (is (thrown? clojure.lang.ExceptionInfo ((instrument/instrument writer-monad boom) 1))))

  (testing ":attempt decides what is caught"
    (let [catch-all (fn [thunk] (try [(thunk) nil] (catch Throwable t [nil t])))]
      (is (= :left (first ((instrument/instrument either (fn [] (assert false))) {:attempt catch-all}))))
      (is (thrown? AssertionError ((instrument/instrument either (fn [] (assert false))))))))

  (testing "unknown options throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"instrument: unknown option :atempt"
                          (instrument/instrument either + {:atempt instrument/attempt})))))

(deftest describe-event
  (is (= "--> f" (instrument/describe-event [:enter "f"])))
  (is (= "args: [1 \"a\"]" (instrument/describe-event [:args '(1 "a")])))
  (is (= "a line" (instrument/describe-event [:output "a line"])))
  (is (= "returning: {:a 1}" (instrument/describe-event [:return {:a 1}])))
  (is (= "<-- f" (instrument/describe-event [:exit "f"]))))

(def ^:private logged-options
  "traced's options for `logged`, as traced-options fills them in."
  {:entry instrument/describe-event :attempt instrument/attempt})

(deftest then
  (is (= [2 [:a :b]] (@#'instrument/then writer-monad [1 [:a]] (fn [] [2 [:b]])))))

(deftest record
  (testing "an entry is told"
    (is (= {:value nil :logs ["--> f"]} (@#'instrument/record logged logged-options [:enter "f"]))))
  (testing "nil records nothing"
    (is (= {:value nil :logs []} (@#'instrument/record logged (assoc logged-options :entry (constantly nil)) [:enter "f"]))))
  (testing "an entry that throws is a failure"
    (is (contains? (@#'instrument/record logged (assoc logged-options :entry boom) [:enter "f"]) :error))))

(deftest record-all
  (is (= {:value nil :logs ["--> f" "<-- f"]}
         (@#'instrument/record-all logged logged-options [[:enter "f"] [:exit "f"]]))))

(deftest printed-lines
  (let [writer-with-text (doto (java.io.StringWriter.) (.write "a\n\n  \nb\n"))]
    (is (= ["a" "b"] (@#'instrument/printed-lines writer-with-text)))))

(deftest call-capturing
  (testing "the outcome and the printed lines"
    (is (= [["x!" nil] ["shouting x"]]
           (@#'instrument/call-capturing shout ["x"] {:attempt instrument/attempt :capture-output? true}))))
  (testing "without capture, output goes to *out*"
    (is (= "shouting x\n"
           (with-out-str (@#'instrument/call-capturing shout ["x"] {:attempt instrument/attempt :capture-output? false})))))
  (testing "a failure keeps what was printed before it"
    (let [[[_ failure] printed] (@#'instrument/call-capturing (fn [] (println "before") (boom))
                                                     []
                                                     {:attempt instrument/attempt :capture-output? true})]
      (is (some? failure))
      (is (= ["before"] printed)))))

(deftest returning
  (is (= {:value 3 :logs [:f "returning: 3"]}
         (@#'instrument/returning logged logged-options {:value 3 :logs [:f]})))
  (is (= {:error :bad :logs []}
         (@#'instrument/returning logged logged-options {:error :bad :logs []}))
      "nothing is recorded after a failure"))

(deftest run-call
  (let [options (merge logged-options {:result (partial m/pure logged) :capture-output? true})]
    (is (= {:value "x!" :logs ["shouting x" "returning: \"x!\""]}
           (@#'instrument/run-call logged shout options ["x"])))
    (is (contains? (@#'instrument/run-call logged boom options []) :error))))

(deftest with-exit
  (is (= {:value 1 :logs [:a "<-- f"]}
         (@#'instrument/with-exit logged logged-options "f" {:value 1 :logs [:a]})))
  (is (= {:error :bad :logs [:a "<-- f"]}
         (@#'instrument/with-exit logged logged-options "f" {:error :bad :logs [:a]}))
      "the exit is recorded after a failure too, and the failure stays"))

(deftest traced-options
  (let [options (@#'instrument/traced-options either shout {})]
    (is (= "monad.instrument-test/shout" (:name options)))
    (is (= instrument/describe-event (:entry options)))
    (is (= [:right 1] ((:result options) 1)))
    (is (true? (:capture-output? options)))
    (is (= instrument/attempt (:attempt options))))
  (is (= @#'instrument/run-plainly (:attempt (@#'instrument/traced-options writer-monad shout {})))
      "a monad that can't fail runs calls plainly")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"traced: unknown option :nmae"
                        (@#'instrument/traced-options either shout {:nmae "x"}))))

(deftest traced
  (testing "a call, recorded"
    (is (= {:value "x!"
            :logs ["--> monad.instrument-test/shout" "args: [\"x\"]" "shouting x" "returning: \"x!\"" "<-- monad.instrument-test/shout"]}
           ((instrument/traced logged shout) "x"))))

  (testing "a failure is recorded up to the throw, then the exit"
    (let [result ((instrument/traced logged boom {:name "boom"}) 1)]
      (is (= "boom" (ex-message (:error result))))
      (is (= ["--> boom" "args: [1]" "<-- boom"] (:logs result)))))

  (testing "in Writer, which can't fail, exceptions propagate"
    (is (= ["x!" ["--> shout" "args: [\"x\"]" "shouting x" "returning: \"x!\"" "<-- shout"]]
           ((instrument/traced writer-monad shout {:name "shout"}) "x")))
    (is (thrown? clojure.lang.ExceptionInfo ((instrument/traced writer-monad boom) 1))))

  (testing ":entry chooses the entries, nil leaves an event out"
    (let [only-args (fn [[kind detail]] (when (= :args kind) [:args (vec detail)]))]
      (is (= {:value "x!" :logs [[:args ["x"]]]}
             ((instrument/traced logged shout {:entry only-args}) "x")))))

  (testing ":around runs the call"
    (let [doubled-args (fn [run args] (run (map (fn [x] (* 2 x)) args)))]
      (is (= 6 (:value ((instrument/traced logged + {:around doubled-args :entry (constantly nil)}) 1 2))))))

  (testing ":result puts the value into the monad: a monadic value keeps its log"
    (let [unwrap (fn [value] (if (map? value) value (m/pure logged value)))
          step (fn [x] {:value (inc x) :logs ["step's own"]})]
      (is (= ["--> f" "args: [1]" "step's own" "returning: 2" "<-- f"]
             (:logs ((instrument/traced logged step {:name "f" :result unwrap}) 1))))))

  (testing ":capture-output? false leaves the output alone"
    (is (= "shouting x\n"
           (with-out-str ((instrument/traced logged shout {:capture-output? false}) "x")))))

  (testing "on the Bucket monad"
    (let [result ((instrument/traced bm/instance shout {:name "shout"}) "x")]
      (is (= "x!" (:value result)))
      (is (= ["--> shout" "args: [\"x\"]" "shouting x" "returning: \"x!\"" "<-- shout"]
             (map :value (:logs result)))))))

(deftest instrument-ns
  (let [string-fns (instrument/instrument-ns either 'clojure.string)]
    (is (= [:right "A"] ((:upper-case string-fns) "a")))
    (is (= :left (first ((:upper-case string-fns) nil))) "the NullPointerException is a failure"))
  (testing "macros and multimethods are left out"
    (let [core-fns (instrument/instrument-ns either 'clojure.core)]
      (is (contains? core-fns :inc))
      (is (not (contains? core-fns :when)))
      (is (not (contains? core-fns :print-method)))))
  (testing "with traced"
    (let [traced-fns (instrument/instrument-ns logged 'clojure.string instrument/traced)]
      (is (= ["--> clojure.string/upper-case" "args: [\"a\"]" "returning: \"A\"" "<-- clojure.string/upper-case"]
             (:logs ((:upper-case traced-fns) "a")))))))
