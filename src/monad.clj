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
                                              = (bind m mv (fn [x] (bind m (f x) g)))")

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
  [m f mv]
  (bind m mv (fn [x] (->> x
                          f
                          (pure m)))))

(defn join
  "Flatten a monadic value whose value is itself a monadic value."
  [m mmv]
  (bind m mmv identity))

(defn >=>
  "Left-to-right Kleisli composition: ((>=> m f g) x) = (bind m (f x) g)."
  [m f g]
  (fn [x] (bind m (f x) g)))

(defn- conj-m
  "Bind the monadic vector `macc`, then `mv`, and conj mv's value onto it."
  [m macc mv]
  (bind m macc (fn [xs] (fmap m (fn [x] (conj xs x)) mv))))

(defn sequence-m
  "Turn a sequence of monadic values into one monadic value holding the vector
   of their values, binding them in order."
  [m mvs]
  (->> mvs
       (reduce (partial conj-m m) (pure m []))))

(defn map-m
  "Call `f` (value -> monadic value) on each of `xs` and sequence the results."
  [m f xs]
  (->> xs
       (map f)
       (sequence-m m)))

(defn lift
  "Turn the plain function `f` of any number of arguments into one that takes
   and returns monadic values."
  [m f]
  (fn [& mvs]
    (->> mvs
         (sequence-m m)
         (fmap m (fn [args] (apply f args))))))
