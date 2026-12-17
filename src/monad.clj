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

(defn arr
  "The plain function `f` of any number of arguments as a Kleisli arrow:
   ((arr m f) x y) = (pure m (f x y)). Composing arrows composes the
   functions: (>=> m (arr m f) (arr m g)) = (arr m (comp g f))."
  [m f]
  (fn [& args]
    (pure m (apply f args))))

(defn- conj-m
  "Bind the monadic vector `macc`, then call `f` on `x` and conj the value of
   its result onto the vector. `f` is called inside the bind, so it only runs
   when `macc` holds a value: once an earlier item failed, it isn't called."
  [m f macc x]
  (bind m macc (fn [xs] (fmap m (fn [y] (conj xs y)) (f x)))))

(defn map-m
  "Call `f` (value -> monadic value) on each of `xs` in order and collect the
   results into one monadic value holding the vector of their values. `f`
   isn't called on the items after one fails."
  [m f xs]
  (->> xs
       (reduce (partial conj-m m f) (pure m []))))

(defn sequence-m
  "Turn a sequence of monadic values into one monadic value holding the vector
   of their values, binding them in order."
  [m mvs]
  (map-m m identity mvs))

(defn lift
  "Turn the plain function `f` of any number of arguments into one that takes
   and returns monadic values."
  [m f]
  (fn [& mvs]
    (->> mvs
         (sequence-m m)
         (fmap m (fn [args] (apply f args))))))
