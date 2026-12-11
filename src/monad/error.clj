(ns monad.error
  "MonadError: a monad whose values can fail. Optional: implement it next to
   `monad/Monad` on the same instance. monad.instrument uses it to turn
   exceptions into failures.")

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
  [m]
  (satisfies? MonadError m))
