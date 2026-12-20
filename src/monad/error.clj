(ns monad.error
  "MonadError: a monad whose values can fail. Optional: implement it next to
   `monad/Monad` on the same instance. `attempting` turns a function that throws into a
   Kleisli arrow that fails."
  (:require [bucket.types :refer [AnyFn AttemptFn Attempted MonadInstance Thunk]]
            [monad]))

(defprotocol MonadError
  "A monad whose values can fail. Implement it on the same instance as
   `Monad`. Laws:
   - (bind m (throw-error m e) f)               = (throw-error m e)
   - (catch-error m (throw-error m e) handler)  = (handler e)
   - (catch-error m (pure m a) handler)         = (pure m a)"
  (throw-error [m error]
    "A failed monadic value carrying `error` (throwError).")
  (catch-error [m mv handler]
    "`mv` when it didn't fail; otherwise (handler error), where `error` is
     what mv failed with (catchError)."))

(defn can-fail?
  "Does the monad instance `m` implement MonadError?"
  {:malli/schema [:=> [:cat MonadInstance] :boolean]}
  [m]
  (satisfies? MonadError m))

(defn attempt
  "Call `thunk` and return [value nil], or [nil exception] when it throws an
   Exception. Errors (StackOverflowError, OutOfMemoryError, ...) propagate.
   After an InterruptedException the thread's interrupt flag is set again,
   so code further up still sees the request to stop."
  {:malli/schema [:=> [:cat Thunk] Attempted]}
  [thunk]
  (try
    [(thunk) nil]
    (catch Exception e
      (when (instance? InterruptedException e)
        (.interrupt (Thread/currentThread)))
      [nil e])))

(defn attempting
  "The plain function `f` as a Kleisli arrow that fails instead of
   throwing: ((attempting m f) x) = (pure m (f x)), or (throw-error m e)
   when (f x) throws e. `attempt` decides what is caught: (fn [thunk]
   [value nil] or [nil throwable]), default `attempt` (every Exception).
   For a monad that can't fail, use monad/arr."
  {:malli/schema [:function
                 [:=> [:cat MonadInstance AnyFn] AnyFn]
                 [:=> [:cat MonadInstance AnyFn AttemptFn] AnyFn]]}
  ([m f]
   (attempting m f attempt))
  ([m f attempt]
   (fn [& args]
     (let [[value failure] (attempt (fn [] (apply f args)))]
       (if failure
         (throw-error m failure)
         (monad/pure m value))))))
