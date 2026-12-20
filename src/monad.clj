(ns monad
  "A plain monad: the `Monad` protocol (pure and bind) and the operations
   derived from it. Nothing here knows about any particular monad.

   Every operation takes the monad instance `m` as its first argument, so
   monads whose values are plain data (maps, vectors) work too: dispatch is
   on the instance, not on the monadic value.

   An instance must satisfy the monad laws:
   - left identity:  (bind m (pure m a) f)    = (f a)
   - right identity: (bind m mv (fn [x] (pure m x)))
                                              = mv
   - associativity:  (bind m (bind m mv f) g)
                                              = (bind m mv (fn [x] (bind m (f x) g)))"
  (:require [bucket.types :refer [AnyFn Arrow MonadInstance PureFn]]))

(defprotocol Monad
  "A monad instance. Implement it on an object that stands for the monad (not
   on its values) and pass that object as `m` to every operation."
  (pure [m v]
    "Wrap the plain value `v` in the monad (return).")
  (bind [m mv f]
    "Feed the value inside `mv` to `f` (value -> monadic value) and return
     the resulting monadic value (>>=)."))

(defn fmap
  "Apply the plain function `f` to the value inside `mv`."
  {:malli/schema [:=> [:cat MonadInstance PureFn :any] :any]}
  [m f mv]
  (bind m mv (fn [x] (->> x
                          f
                          (pure m)))))

(defn join
  "Flatten a monadic value whose value is itself a monadic value."
  {:malli/schema [:=> [:cat MonadInstance :any] :any]}
  [m mmv]
  (bind m mmv identity))

(defn >=>
  "Left-to-right Kleisli composition: ((>=> m f g) x) = (bind m (f x) g)."
  {:malli/schema [:=> [:cat MonadInstance Arrow Arrow] Arrow]}
  [m f g]
  (fn [x] (bind m (f x) g)))

(defn arr
  "The plain function `f` of any number of arguments as a Kleisli arrow:
   ((arr m f) x y) = (pure m (f x y)). Composing arrows composes the
   functions: (>=> m (arr m f) (arr m g)) = (arr m (comp g f))."
  {:malli/schema [:=> [:cat MonadInstance AnyFn] AnyFn]}
  [m f]
  (fn [& args]
    (pure m (apply f args))))

(defn- conj-m
  "Bind accumulator `macc`, then conj (f x)'s value onto it. f is called
   inside the bind, so it never runs once an earlier item failed."
  {:malli/schema [:=> [:cat MonadInstance Arrow :any :any] :any]}
  [m f macc x]
  (bind m macc (fn [xs] (fmap m (fn [y] (conj xs y)) (f x)))))

(defn map-m
  "Call `f` (value -> monadic value) on each of `xs` in order and collect the
   results into one monadic value holding the vector of their values. `f`
   isn't called on the items after one fails."
  {:malli/schema [:=> [:cat MonadInstance Arrow seqable?] :any]}
  [m f xs]
  (->> xs
       (reduce (partial conj-m m f) (pure m []))))

(defn sequence-m
  "Turn a sequence of monadic values into one monadic value holding the vector
   of their values, binding them in order."
  {:malli/schema [:=> [:cat MonadInstance seqable?] :any]}
  [m mvs]
  (map-m m identity mvs))

(defn lift
  "Turn the plain function `f` of any number of arguments into one that takes
   and returns monadic values."
  {:malli/schema [:=> [:cat MonadInstance AnyFn] AnyFn]}
  [m f]
  (fn [& mvs]
    (->> mvs
         (sequence-m m)
         (fmap m (fn [args] (apply f args))))))
