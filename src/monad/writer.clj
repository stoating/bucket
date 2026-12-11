(ns monad.writer
  "MonadWriter: a monad whose values carry a log. Optional: implement it next
   to `monad/Monad` on the same instance. monad.instrument/traced uses it to
   record calls.")

(defprotocol MonadWriter
  "A monad whose values carry a log. Implement it on the same instance as
   `Monad`; binding appends the logs in order."
  (tell [m entry]
    "A monadic value holding nil and the log `entry` (tell)."))
