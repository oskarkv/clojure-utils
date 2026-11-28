(ns oskarkv.utils.impl
  (:require
   [clojure.pprint :as pp]
   [clojure.walk :as walk])
  #?(:cljs (:require-macros [oskarkv.utils.impl])))

(defn unqualify-syms*
  "Returns `code` but where any occurrence of the symbols in `syms` has
   been unqualified. The symbols are matched by name, whatever their
   namespaces are."
  [syms code]
  (let [names (set (map name syms))]
    (walk/postwalk
     #(if (and (symbol? %) (contains? names (name %)))
        (symbol (name %))
        %)
     code)))

(defn reversed-reductions
  "Returns a function that is like a `reductions`-like `base-fn`, but
   reduces from right to left. If `base-fn` returns nil, so does the
   returned function."
  [base-fn]
  (fn
    ([f coll] (some-> (base-fn f (reverse coll)) reverse))
    ([f init coll] (some-> (base-fn f init (reverse coll)) reverse))))

(defn private-symbol
  "Adds :private true to the metadata of `sym`."
  [sym]
  (vary-meta sym assoc :private true))

;; The macros are only needed when compiling, which happens in Clojure.
#?(:clj
   (do
     (defmacro defprivatedef
       "Defines a private version of `deffer` with the name `name`."
       [name deffer]
       `(defmacro ~name [inner-name# & rest#]
          (list* ~deffer (private-symbol inner-name#) rest#)))

     (defmacro make-v-and-str-fns
       "Defines v and -str versions of already existing functions in
        `syms`, like `mapv` for `map`, that return vectors and strings
        instead of seqs. Symbols ending in v or -str can be given in
        `exceptions` (a collection) to skip defining that function."
       [exceptions & syms]
       (letfn [(make-fns [sym]
                 (let [ex (set exceptions)
                       m (meta (resolve sym))
                       args (:arglists m)
                       sym-fn #(symbol (str (name sym) %))
                       meta-fn #(with-meta (sym-fn %) {:arglists `'~args})
                       v-sym (meta-fn "v")
                       str-sym (meta-fn "-str")]
                   `(do
                      ~(when-not (ex v-sym)
                         `(def ~v-sym
                            ~(str "Like `" sym
                                  "`, but calls `vec` on the result.")
                            (comp vec ~sym)))
                      ~(when-not (ex str-sym)
                         `(def ~str-sym
                            ~(str "Like `" sym
                                  "`, but applies `str` to the result.")
                            (comp #(apply str %) ~sym))))))]
         `(do ~@(map make-fns syms))))

     (defmacro define-ordinal-functions
       "Defines functions third, fourth, ..., tenth to get those elements
        from a collection. Also defines firstv, secondv, ..., tenthv to get
        elements out of vectors, faster than using first, second, etc.
        Like `first` and `second`, they all return nil if the collection is
        too short."
       []
       (let [regular (range 2 10)
             vs (range 0 10)
             ordinal #(pp/cl-format nil "~:R" (inc %))]
         `(do
            ~@(for [n regular :let [ord (ordinal n)]]
                `(defn ~(symbol ord)
                   ~(str "Gets the " ord " element from a collection.")
                   [~'coll]
                   (first (nthnext ~'coll ~n))))
            ~@(for [n vs :let [ord (ordinal n)]]
                `(defn ~(symbol (str ord "v"))
                   ~(str "Gets the " ord " element from a vector."
                         " Faster than `" ord "`.")
                   [~'v]
                   (nth ~'v ~n nil))))))))
