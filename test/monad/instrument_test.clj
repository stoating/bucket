(ns monad.instrument-test
  "Tests of monad.instrument, one deftest per function: the standard calls
   first, then the edge cases. Run on the small monads of monad.instances:
   Either can fail, Writer can't, Logged does both."
  (:require [bucket.monad :as bm]
            [clojure.test :refer [deftest is testing]]
            [monad :as m]
            [monad.instances :refer [either logged writer-monad]]
            [monad.instrument :as instrument]))

(defn- boom [& _] (throw (ex-info "boom" {})))

(defn- shout [x]
  (println "shouting" x)
  (str x "!"))

(def ^:private logged-options
  "traced's options for `logged`, as traced-options fills them in."
  {:entry instrument/describe-event :attempt instrument/attempt})

(deftest attempt
  (testing "standard: a value, or the exception thrown"
    (is (= [3 nil] (instrument/attempt (fn [] 3))))
    (let [[value failure] (instrument/attempt boom)]
      (is (nil? value))
      (is (= "boom" (ex-message failure)))))
  (testing "edge: a nil value is still a success"
    (is (= [nil nil] (instrument/attempt (fn [] nil)))))
  (testing "edge: an interrupt sets the thread's interrupt flag again"
    (let [[_ failure] (instrument/attempt (fn [] (throw (InterruptedException.))))
          flag-set? (Thread/interrupted)]
      (is (instance? InterruptedException failure))
      (is flag-set? "the flag was set (reading it clears it again)"))))

(deftest run-plainly
  (testing "standard: the value, never a failure"
    (is (= [3 nil] (@#'instrument/run-plainly (fn [] 3)))))
  (testing "edge: an exception escapes"
    (is (thrown? clojure.lang.ExceptionInfo (@#'instrument/run-plainly boom)))))

(deftest attempt-for
  (testing "standard: a monad that can fail uses the attempt function"
    (is (= instrument/attempt (@#'instrument/attempt-for either instrument/attempt))))
  (testing "standard: a monad that can't fail runs calls plainly"
    (is (= @#'instrument/run-plainly (@#'instrument/attempt-for writer-monad instrument/attempt)))))

(deftest instrument
  (testing "standard: the result in the monad"
    (is (= [:right 3] ((instrument/instrument either +) 1 2)))
    (is (= [3 []] ((instrument/instrument writer-monad +) 1 2))))
  (testing "standard: with MonadError, an exception becomes a failure"
    (let [[side failure] ((instrument/instrument either boom) 1)]
      (is (= :left side))
      (is (= "boom" (ex-message failure)))))
  (testing "standard: without MonadError, exceptions propagate"
    (is (thrown? clojure.lang.ExceptionInfo ((instrument/instrument writer-monad boom) 1))))
  (testing "standard: :attempt decides what is caught"
    (let [catch-all (fn [thunk] (try [(thunk) nil] (catch Throwable t [nil t])))]
      (is (= :left (first ((instrument/instrument either (fn [] (assert false)) {:attempt catch-all})))))
      (is (thrown? AssertionError ((instrument/instrument either (fn [] (assert false))))))))
  (testing "edge: a nil result is a success holding nil"
    (is (= [:right nil] ((instrument/instrument either (constantly nil))))))
  (testing "edge: an unknown option throws when instrumenting, not when calling"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"instrument: unknown option :atempt"
                          (instrument/instrument either + {:atempt instrument/attempt})))))

(deftest describe-event
  (testing "standard: one line of text per event"
    (is (= "--> f" (instrument/describe-event [:enter "f"])))
    (is (= "args: [1 \"a\"]" (instrument/describe-event [:args '(1 "a")])))
    (is (= "a line" (instrument/describe-event [:output "a line"])))
    (is (= "returning: {:a 1}" (instrument/describe-event [:return {:a 1}])))
    (is (= "<-- f" (instrument/describe-event [:exit "f" nil]))))
  (testing "edge: no arguments, a nil return, and an exit after a failure"
    (is (= "args: []" (instrument/describe-event [:args nil])))
    (is (= "returning: nil" (instrument/describe-event [:return nil])))
    (is (= "<-- f" (instrument/describe-event [:exit "f" (ex-info "boom" {})])))))

(deftest then
  (testing "standard: binds the first, ignores its value, continues with the second"
    (is (= [2 [:a :b]] (@#'instrument/then writer-monad [1 [:a]] (fn [] [2 [:b]])))))
  (testing "edge: after a failure the second isn't made"
    (is (= [:left :bad] (@#'instrument/then either [:left :bad] (fn [] (throw (ex-info "never called" {}))))))))

(deftest record
  (testing "standard: an entry is told"
    (is (= {:value nil :logs ["--> f"]} (@#'instrument/record logged logged-options [:enter "f"]))))
  (testing "edge: nil records nothing"
    (is (= {:value nil :logs []} (@#'instrument/record logged (assoc logged-options :entry (constantly nil)) [:enter "f"]))))
  (testing "edge: an entry that throws is a failure"
    (is (contains? (@#'instrument/record logged (assoc logged-options :entry boom) [:enter "f"]) :error))))

(deftest record-all
  (testing "standard: the events' entries, in order"
    (is (= {:value nil :logs ["--> f" "<-- f"]}
           (@#'instrument/record-all logged logged-options [[:enter "f"] [:exit "f" nil]]))))
  (testing "edge: no events records nothing"
    (is (= {:value nil :logs []} (@#'instrument/record-all logged logged-options [])))))

(deftest returning
  (testing "standard: the value, followed by its :return entry"
    (is (= {:value 3 :logs [:f "returning: 3"]}
           (@#'instrument/returning logged logged-options {:value 3 :logs [:f]}))))
  (testing "edge: nothing is recorded after a failure"
    (is (= {:error :bad :logs []}
           (@#'instrument/returning logged logged-options {:error :bad :logs []})))))

(deftest run-call
  (let [options (merge logged-options {:result (partial m/pure logged) :capture-stdout? true})]
    (testing "standard: what f printed, then its return"
      (is (= {:value "x!" :logs ["shouting x" "returning: \"x!\""]}
             (@#'instrument/run-call logged shout options ["x"]))))
    (testing "edge: a throw is a failure"
      (is (contains? (@#'instrument/run-call logged boom options []) :error)))
    (testing "edge: blank lines are left out; a last line without a newline is kept"
      (let [printer (fn [] (println "a") (println) (println "  ") (print "b") nil)]
        (is (= ["a" "b" "returning: nil"]
               (:logs (@#'instrument/run-call logged printer options []))))))))

(deftest with-exit
  (testing "standard: the exit follows the value"
    (is (= {:value 1 :logs [:a "<-- f"]}
           (@#'instrument/with-exit logged logged-options "f" {:value 1 :logs [:a]}))))
  (testing "edge: the exit is recorded after a failure too, and the failure stays"
    (is (= {:error :bad :logs [:a "<-- f"]}
           (@#'instrument/with-exit logged logged-options "f" {:error :bad :logs [:a]})))))

(deftest traced-options
  (testing "standard: the defaults, for a monad that can fail"
    (let [options (@#'instrument/traced-options either shout {})]
      (is (= "monad.instrument-test/shout" (:name options)))
      (is (= instrument/describe-event (:entry options)))
      (is (= [:right 1] ((:result options) 1)))
      (is (true? (:capture-stdout? options)))
      (is (= instrument/attempt (:attempt options)))))
  (testing "standard: given options win over the defaults"
    (is (= "mine" (:name (@#'instrument/traced-options either shout {:name "mine"})))))
  (testing "edge: a monad that can't fail runs calls plainly, whatever :attempt says"
    (is (= @#'instrument/run-plainly (:attempt (@#'instrument/traced-options writer-monad shout {:attempt instrument/attempt})))))
  (testing "edge: an unknown option throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"traced: unknown option :nmae"
                          (@#'instrument/traced-options either shout {:nmae "x"})))))

(deftest traced
  (testing "standard: a call, recorded"
    (is (= {:value "x!"
            :logs ["--> monad.instrument-test/shout" "args: [\"x\"]" "shouting x" "returning: \"x!\"" "<-- monad.instrument-test/shout"]}
           ((instrument/traced logged shout) "x"))))
  (testing "standard: a failure is recorded up to the throw, then the exit"
    (let [result ((instrument/traced logged boom {:name "boom"}) 1)]
      (is (= "boom" (ex-message (:error result))))
      (is (= ["--> boom" "args: [1]" "<-- boom"] (:logs result)))))
  (testing "standard: on the Bucket monad"
    (let [result ((instrument/traced bm/instance shout {:name "shout"}) "x")]
      (is (= "x!" (:value result)))
      (is (= ["--> shout" "args: [\"x\"]" "shouting x" "returning: \"x!\"" "<-- shout"]
             (map :value (:logs result))))))
  (testing "standard: :entry chooses the entries, nil leaves an event out"
    (let [only-args (fn [[kind detail]] (when (= :args kind) [:args (vec detail)]))]
      (is (= {:value "x!" :logs [[:args ["x"]]]}
             ((instrument/traced logged shout {:entry only-args}) "x")))))
  (testing "standard: :around runs the call"
    (let [doubled-args (fn [run args] (run (map (fn [x] (* 2 x)) args)))]
      (is (= 6 (:value ((instrument/traced logged + {:around doubled-args :entry (constantly nil)}) 1 2))))))
  (testing "standard: :result puts the value into the monad: a monadic value keeps its log"
    (let [unwrap (fn [value] (if (map? value) value (m/pure logged value)))
          step (fn [x] {:value (inc x) :logs ["step's own"]})]
      (is (= ["--> f" "args: [1]" "step's own" "returning: 2" "<-- f"]
             (:logs ((instrument/traced logged step {:name "f" :result unwrap}) 1))))))
  (testing "standard: :capture-stdout? false leaves the output alone"
    (is (= "shouting x\n"
           (with-out-str ((instrument/traced logged shout {:capture-stdout? false}) "x")))))
  (testing "edge: in Writer, which can't fail, the call is recorded but exceptions propagate"
    (is (= ["x!" ["--> shout" "args: [\"x\"]" "shouting x" "returning: \"x!\"" "<-- shout"]]
           ((instrument/traced writer-monad shout {:name "shout"}) "x")))
    (is (thrown? clojure.lang.ExceptionInfo ((instrument/traced writer-monad boom) 1))))
  (testing "edge: an :entry that throws fails the call"
    (let [bad-return (fn [[kind]] (if (= :return kind) (throw (ex-info "bad entry" {})) (name kind)))
          result ((instrument/traced logged + {:entry bad-return}) 1 2)]
      (is (= "bad entry" (ex-message (:error result))))
      (is (= ["enter" "args" "exit"] (:logs result)) "the exit is still recorded")))
  (testing "edge: each call of the traced function is recorded on its own"
    (let [traced-inc (instrument/traced logged inc {:name "inc"})]
      (is (= (:logs (traced-inc 1)) (:logs (traced-inc 1))))
      (is (= ["--> inc" "args: [5]" "returning: 6" "<-- inc"] (:logs (traced-inc 5)))))))

(deftest instrument-ns
  (testing "standard: each public function by its name, instrumented"
    (let [string-fns (instrument/instrument-ns either 'clojure.string)]
      (is (= [:right "A"] ((:upper-case string-fns) "a")))
      (is (= :left (first ((:upper-case string-fns) nil))) "the NullPointerException is a failure")))
  (testing "standard: with traced"
    (let [traced-fns (instrument/instrument-ns logged 'clojure.string instrument/traced)]
      (is (= ["--> clojure.string/upper-case" "args: [\"a\"]" "returning: \"A\"" "<-- clojure.string/upper-case"]
             (:logs ((:upper-case traced-fns) "a"))))))
  (testing "edge: macros and multimethods are left out"
    (let [core-fns (instrument/instrument-ns either 'clojure.core)]
      (is (contains? core-fns :inc))
      (is (not (contains? core-fns :when)))
      (is (not (contains? core-fns :print-method)))))
  (testing "edge: a namespace that isn't loaded throws, saying to require it"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no namespace no.such.ns is loaded"
                          (instrument/instrument-ns either 'no.such.ns)))))
