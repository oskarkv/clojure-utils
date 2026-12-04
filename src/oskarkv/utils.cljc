(ns oskarkv.utils
  (:require
   #?@(:clj [[clojure.tools.macro]
             [net.cgrand.macrovich :refer [deftime]]])
   [better-cond.core :as bc]
   [oskarkv.utils.impl :as impl]
   [fipp.edn :as pp]
   [com.rpl.specter :as s]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [clojure.math :as math]
   [clojure.set :as set])
  ;; ClojureScript only expands this namespace's own macros when they are
  ;; referred, or called through the alias.
  #?(:cljs (:require-macros
            [oskarkv.utils :as u
             :refer [condf defalias ignore-exception recursive-search-path]]
            [net.cgrand.macrovich :refer [deftime]])))

(deftime
  (defmacro defalias
    "Create a new var, with the value of derefing the var named by
     `target-symbol`, in the current namespace, and copies the metadata of
     `target-symbol`'s var, except for what identifies the target: its name,
     namespace and source location, and `:dynamic` (the alias is not a dynamic
     var). Returns the new var.

     The value is copied once, so redefining the target later does not change
     the alias. In ClojureScript only `:doc` and `:arglists` are copied, and
     the value of the `def` is returned."
    [alias-symbol target-symbol]
    (if (:ns &env)
      (let [resolve (requiring-resolve 'cljs.analyzer.api/resolve)
            info (resolve &env target-symbol)
            m (select-keys info [:doc :arglists])]
        `(def ~(vary-meta alias-symbol merge m) ~target-symbol))
      `(let [var# (var ~target-symbol)
             target-thing# @var#
             meta# (dissoc (meta var#) :name :ns :file :line :column :dynamic)]
         (def ~alias-symbol target-thing#)
         (alter-meta! (var ~alias-symbol) merge meta#)
         (var ~alias-symbol))))

  (defmacro alias-everything
    "Alias everything, except for symbols in `exclude` from the given
     namespace into the current namespace."
    {:style/indent 1}
    [namespace-symbol & exclude]
    `(do
       ~@(for [sym (remove (set exclude)
                           (keys (ns-publics (the-ns namespace-symbol))))]
           (list `defalias sym (symbol (str namespace-symbol) (str sym))))))

  (defalias cond+ bc/cond)
  (defalias defnc bc/defnc)
  (defalias defnc- bc/defnc-)
  (alias-everything clojure.tools.macro))

(impl/define-ordinal-functions)

(deftime
  (impl/defprivatedef def- `def)

  (impl/defprivatedef defmacro- `defmacro)

  (defmacro ignore-exception
    "Evaluates `forms` and if an exception is thrown, instead return `nil`.
     In Clojure only `Exception`s are caught, so `Error`s like the
     `AssertionError` of a failed `:pre` condition are not. In
     ClojureScript anything thrown is caught."
    {:style/indent 0}
    [& forms]
    `(try ~@forms (catch ~(if (:ns &env) :default 'Exception) ~'_ nil)))

  (defn- condf-clauses
    "The nested `if` forms of a `condf`, where the symbol `o` is bound to the
     object."
    [o pairs]
    (cond
      (empty? pairs) nil
      (empty? (next pairs)) (first pairs)
      :else `(if (~(first pairs) ~o)
               ~(second pairs)
               ~(condf-clauses o (nnext pairs)))))

  (defmacro condf
    "Takes an object `obj` and zero or more test-fn/expr `pairs`.
     Evaluates (test-fn `obj`) for each pair in order, and returns the
     expr of the pair if the test-fn returns logical true. A single
     default expression can follow the pairs, and its value will be
     returned if no clause matches. If no pair matches and there is no
     default expression, returns `nil`. `obj` is evaluated once."
    {:style/indent 1}
    [obj & pairs]
    (let [o (gensym "obj")]
      `(let [~o ~obj]
         ~(condf-clauses o pairs)))))

;;§ Specter

(deftime
  (defmacro recursive-search-path
    "A recursive specter path, with the parameters `args`, that navigates
     to `result-path` in every structure that works as a function and
     contains the key `must-arg`, at any depth. The search continues into
     all collections, including the ones that matched."
    [args must-arg result-path]
    `(s/recursive-path ~args p#
       (s/cond-path [#(and (ifn? %) (coll? %)) (s/must ~must-arg)]
                    (s/multi-path ~result-path [s/ALL p#])
                    coll? [s/ALL p#]
                    s/STOP))))

(defn walker*
  "Like `com.rpl.specter/walker`, but ignores exceptions in the given
   function."
  [f]
  (s/walker #(ignore-exception (f %))))

(defn codewalker*
  "Like `com.rpl.specter/codewalker`, but ignores exceptions in the given
   function."
  [f]
  (s/codewalker #(ignore-exception (f %))))

(def find-vals
  "Takes a key `k` and returns a specter navigator that recursively finds
   the values of `k` in a nested data structure. The key can be a key into
   any collection that works as a function."
  (recursive-search-path [k] k k))

(def structs-with
  "Takes a key `k` and returns a specter navigator that recursively finds
   the structures (any coll that works as a function) that contain `k` in
   a nested data structure."
  (recursive-search-path [k] k s/STAY))

;;§ Threading

;;; Threading macros built on one idea: every step is rewritten so that
;;; the previous value is named `$` explicitly, and the whole pipeline
;;; becomes a flat `let` that rebinds `$` once per step.
;;;
;;;     (->>$ s f (map g) (map h))
;;;
;;; expands to
;;;
;;;     (let [$ s
;;;           $ (f $) $ (sequence (comp (map g) (map h)) $)]
;;;       $)
;;;
;;; `expand` is the whole implementation, as four small phases:
;;;
;;; * `parse-stages`: forms to stages (`{:step form}`, plus `:test` for
;;;   the cond family).
;;; * `explicitize`: make `$` explicit in each step.
;;; * `fuse-transducers`: merge runs of transducer calls into one
;;;   `sequence`, or hand them to the consumer that follows.
;;; * `emit`: wrap each stage in its glue and build the `let`.
;;;
;;; The macros differ only in the config map they hand to `expand`.

;;§§ Vocabulary

(deftime
  (def ^:private $sym
    "The symbol `$`. Emit it with `~$sym`: a bare `$` inside a syntax-quote
     would be namespace-qualified."
    '$)

  (defn- fail [msg form]
    (throw (ex-info (str msg ": " (pr-str form)) {:form form})))

  ;;; Resolving symbols. `env` is the `&env` of the macro being expanded.
  ;;; In ClojureScript it is an analyzer environment, which has `:ns`,
  ;;; and the analyzer must do the resolving, since the namespace of
  ;;; `*ns*` is not the one being compiled. `cljs.analyzer` is only
  ;;; loaded then.

  (defn- local? [env sym]
    (contains? (if (:ns env) (:locals env) env) sym))

  (defn- clj-resolve [sym]
    (try (resolve sym) (catch ClassNotFoundException _ nil)))

  (defn- resolve-name
    "The fully qualified name of the var that `sym` resolves to in `env`, or
     nil. A local shadows any var. A `cljs.core` var is named as the
     `clojure.core` one, so that the registries serve both languages."
    [env sym]
    (when (and (symbol? sym) (not (local? env sym)))
      (if (:ns env)
        (let [resolve (requiring-resolve 'cljs.analyzer.api/resolve)
              qsym (:name (resolve env sym))]
          (when (qualified-symbol? qsym)
            (if (= "cljs.core" (namespace qsym))
              (symbol "clojure.core" (name qsym))
              qsym)))
        (let [x (clj-resolve sym)]
          (when (var? x) (symbol x))))))

  (defn- resolve-macro
    "The var of the macro that `sym` resolves to in `env`, or nil."
    [env sym]
    (when (and (symbol? sym) (not (local? env sym)))
      (if (:ns env)
        ((requiring-resolve 'cljs.analyzer/get-expander) sym env)
        (let [x (clj-resolve sym)]
          (when (and (var? x) (:macro (meta x))) x)))))

  ;;§§ The registries

  (defonce ^:private transducers (atom {}))
  (defonce ^:private consumers (atom {}))

  (defn- as-arities [x]
    (if (coll? x) (set x) #{x}))

  (defn register-transducer!
    "Declares that `(v a1 .. an)` returns a transducer for each n in `arities`
     (a number, or a collection of numbers). `v` is a var, or a fully qualified
     symbol.

     Options:

     * `:coll-arity?` (default true): `(v a1 .. an coll)` is equivalent to
       `(sequence (v a1 .. an) coll)`. The threading macros rely on that
       promise: they leave a lone call as written and fuse runs of calls. When
       it is false, a lone call becomes `(sequence (v a1 .. an) $)`.
     * `:absorbable?` (default true): the transducer behaves the same whoever
       consumes it. Set this to false for a transducer like `halt-when`, whose
       result replaces the result of a reduction, so that `mapv` or `into` would
       see something other than a collection. A run that contains one is never
       handed to a consumer (see `register-consumer!`).

     The registry is read when a threading form is compiled, so register before
     the first use: above it in the same namespace, or in a namespace it
     requires."
    [v arities & {:keys [coll-arity? absorbable?]
                  :or {coll-arity? true absorbable? true}}]
    (swap! transducers assoc (symbol v)
           {:arities (as-arities arities)
            :coll-arity? coll-arity?
            :absorbable? absorbable?})
    v)

  (defn register-consumer!
    "Declares that `(v a1 .. an coll)` is a consumer for each n in `arities`: a
     function that takes a whole collection and reduces it to something else.
     `v` is a var, or a fully qualified symbol.

     When a run of transducer calls comes directly before a call to a consumer,
     the consumer receives the run instead of the lazy seq the run would
     produce: `(mapv f $)` becomes `(mapv f (eduction xf... $))`. Registering is
     a promise that the consumer:

     * reads `coll` once, with `reduce`, `seq` or iteration. An eduction redoes
       its work on every traversal.
     * does not need `coll` to be `counted?`, indexed, or any particular type.
     * does not return `coll` or hold on to it.

     Some functions that look like consumers don't qualify, which is why they
     aren't registered. `count` throws on an eduction, `sort` traverses its
     argument twice, and `reduce` without an init is not equivalent.

     The registry is read when a threading form is compiled, so register before
     the first use."
    [v arities]
    (swap! consumers assoc (symbol v) {:arities (as-arities arities)})
    v)

  (defn- lookup [env registry head]
    (some->> (resolve-name env head) (get @registry)))

  ;; The built-ins are registered the way anyone else's would be.
  (doseq [v [#'map #'mapcat #'filter #'remove #'take #'take-while #'take-nth
             #'drop #'drop-while #'keep #'keep-indexed #'map-indexed
             #'partition-all #'partition-by #'interpose]]
    (register-transducer! v 1))
  (doseq [v [#'distinct #'dedupe]]
    (register-transducer! v 0))
  (register-transducer! #'halt-when #{1 2}
                        :coll-arity? false
                        :absorbable? false)

  (doseq [v [#'mapv #'filterv #'run! #'group-by]]
    (register-consumer! v 1))
  (doseq [v [#'vec #'set #'frequencies]]
    (register-consumer! v 0))
  (register-consumer! #'into #{1 2})
  (register-consumer! #'reduce 2)
  (register-consumer! #'transduce #{2 3})

  ;;§§ Detecting `$`

  (defn- outer-args
    "For a call to one of our macros, the number of leading arguments that are
     evaluated in the caller's scope. The macro binds `$` itself for the rest.
     Nil for any other head."
    [env head]
    (some-> (resolve-macro env head) meta ::outer-args))

  (defn- mentions-$?
    "Does `form` use `$`? Quoted data is ignored, and so is everything in a call
     to one of our macros that is evaluated in the macro's own scope, where `$`
     means something else."
    [env form]
    (let [mentions? #(mentions-$? env %)]
      (cond
        (= $sym form) true
        (not (coll? form)) false
        (not (seq? form)) (boolean (some mentions? form))
        (= 'quote (first form)) false
        :else (if-let [n (outer-args env (first form))]
                (boolean (some mentions? (take n (rest form))))
                (boolean (some mentions? form))))))

  ;;; Multi-binding conditionals
  ;;;
  ;;; `clojure.core` has no versions of `if-let`, `when-let`, `if-some` and
  ;;; `when-some` that take several bindings. The structural macros know about
  ;;; them, so they are defined here.

  (defn- nest-bindings
    "Wraps `body` in one `binder` form (`when-let` or `when-some`) per binding
     pair. `body` runs only if every right-hand side passes, and each pair sees
     the ones before it."
    [binder bindings body]
    (when-not (and (vector? bindings) (even? (count bindings)))
      (fail "Expected a binding vector with an even number of forms" bindings))
    (reduce (fn [inner [pattern expr]] `(~binder [~pattern ~expr] ~inner))
            body
            (reverse (partition 2 bindings))))

  (defn- if-all
    "Wraps the result of `then` in a vector, so that it is truthy even when it
     is nil or false, and `else` appears in the expansion exactly once."
    [binder bindings then else]
    `(if-let [[result#] ~(nest-bindings binder bindings [then])]
       result#
       ~else))

  (defmacro if-lets
    "Like `if-let`, but with any number of bindings. `then` is evaluated if all
     the right-hand sides are logical true, otherwise `else` is."
    ([bindings then] `(if-lets ~bindings ~then nil))
    ([bindings then else] (if-all `when-let bindings then else)))

  (defmacro when-lets
    "Like `when-let`, but with any number of bindings."
    [bindings & body]
    (nest-bindings `when-let bindings `(do ~@body)))

  (defmacro if-somes
    "Like `if-some`, but with any number of bindings. `then` is evaluated if all
     the right-hand sides are non-nil, otherwise `else` is."
    ([bindings then] `(if-somes ~bindings ~then nil))
    ([bindings then else] (if-all `when-some bindings then else)))

  (defmacro when-somes
    "Like `when-some`, but with any number of bindings."
    [bindings & body]
    (nest-bindings `when-some bindings `(do ~@body)))

  ;;; Structural forms (the + macros)
  ;;;
  ;;; Each rule takes the config and a form, and returns the form with `$`
  ;;; threaded into its bodies and branches. Headers (tests, bindings, the
  ;;; expression of a `case`) are left alone, so they see the incoming `$`.

  (declare expand explicitize)

  (defn- pipeline
    "Threads the incoming `$` through the forms of a body. Inside a body there
     are no tests, so a cond family continues as a plain one."
    [cfg body]
    (expand (cond-> cfg (= :cond (:glue cfg)) (assoc :glue :plain))
            $sym
            body))

  (defn- thread-pairs
    "For each `test step` pair: the test is left alone and the step is
     threaded."
    [cfg pairs]
    (mapcat (fn [[test step]] [test (explicitize cfg step)]) pairs))

  (defn- body-rule
    "`(head header1 .. headerN body...)` becomes
     `(head header1 .. headerN <pipeline of body>)`."
    [n]
    (fn [cfg [head & args]]
      (let [[headers body] (split-at n args)]
        `(~head ~@headers ~(pipeline cfg body)))))

  (defn- when-rule
    "`(when test body...)` becomes `(if test <pipeline of body> $)`, and
     likewise for the `-not`, `-let`, `-lets`, `-some` and `-somes` variants.
     `if-head` is the symbol to emit in place of `when`."
    [if-head]
    (fn [cfg [_ header & body]]
      `(~if-head ~header ~(pipeline cfg body) ~$sym)))

  (defn- if-rule
    "`(if test then else?)` becomes `(if test then' else')`, where a missing
     else is `$`."
    [cfg [head header then & more :as form]]
    (when-not (<= 3 (count form) 4)
      (fail "Expected a test and one or two branches" form))
    `(~head ~header ~(explicitize cfg then)
      ~(if more (explicitize cfg (first more)) $sym)))

  (defn- cond-rule
    "Threads each step of a `cond`, and adds `:else $` unless there already is a
     catch-all clause."
    [cfg [head & clauses :as form]]
    (when (odd? (count clauses))
      (fail "cond requires an even number of forms" form))
    (let [pairs (partition 2 clauses)
          else? (contains? #{:else true} (first (last pairs)))]
      `(~head ~@(thread-pairs cfg pairs)
        ~@(when-not else? [:else $sym]))))

  (defn- case-rule
    "`(case expr test result ... default?)`. The tests are constants, so only
     the results and the default are threaded. A missing default is `$`, as for
     `cond`. Plain `case` would throw instead. `condf` has the same shape, and
     its tests are functions of `expr`, not of `$`, so they are left alone
     too."
    [cfg [head expr & clauses]]
    `(~head ~expr
      ~@(thread-pairs cfg (partition 2 clauses))
      ~(if (odd? (count clauses))
         (explicitize cfg (last clauses))
         $sym)))

  (defn- condp-clauses
    "Threads the clauses that follow the predicate and expression of a `condp`.

     * `test result`: the result is threaded.
     * `test :>> f`: left alone. `f` receives the value of `(pred test expr)`,
       not `$`, and what it returns becomes the new `$`.
     * A last form on its own is the default, and is threaded.
     * If there is no default, `$` is added."
    [cfg clauses]
    (let [n (count clauses)]
      (cond
        (zero? n) [$sym]
        (= 1 n) [(explicitize cfg (first clauses))]
        (and (<= 3 n) (= :>> (second clauses)))
        (concat (take 3 clauses) (condp-clauses cfg (drop 3 clauses)))
        :else
        (let [[test step] clauses]
          (concat [test (explicitize cfg step)]
                  (condp-clauses cfg (drop 2 clauses)))))))

  (defn- condp-rule [cfg [head pred expr & clauses]]
    `(~head ~pred ~expr ~@(condp-clauses cfg clauses)))

  (defn- clause? [kind form]
    (and (seq? form) (= kind (first form))))

  (defn- try-rule
    "The body and every `catch` body become pipelines. A `catch` pipeline starts
     from the incoming `$`, not from whatever the body managed to compute.
     `finally` is left alone, because its value is discarded."
    [cfg [head & forms]]
    (let [handler? #(or (clause? 'catch %) (clause? 'finally %))
          [body clauses] (split-with (complement handler?) forms)]
      `(~head ~(pipeline cfg body)
        ~@(map (fn [clause]
                 (if (clause? 'catch clause)
                   (let [[k ex e & handler-body] clause]
                     `(~k ~ex ~e ~(pipeline cfg handler-body)))
                   clause))
               clauses))))

  (def ^:private structural-rules
    "One entry per form. Adding an entry is all it takes to teach the +
     macros a new form. An entry is keyed by the var the head of the
     form resolves to, as `resolve-name` names it, or by the symbol for
     a special form."
    {`binding (body-rule 1)
     `case case-rule
     `cond cond-rule
     `condp condp-rule
     `condp* condp-rule
     `condf case-rule
     'do (body-rule 0)
     'if if-rule
     `if-let if-rule
     `if-lets if-rule
     `if-not if-rule
     `if-some if-rule
     `if-somes if-rule
     `let (body-rule 1)
     'try try-rule
     `when (when-rule `if)
     `when-let (when-rule `if-let)
     `when-lets (when-rule `if-lets)
     `when-not (when-rule `if-not)
     `when-some (when-rule `if-some)
     `when-somes (when-rule `if-somes)
     `with-open (body-rule 1)})

  (defn- structural-rule
    "The rule for `form`, if its head is one of the structural forms where the
     threading macro is expanded, with the environment `env`. A local with the
     name of a macro shadows the macro."
    [env form]
    (when (and (seq? form) (symbol? (first form)))
      (let [head (first form)]
        (get structural-rules
             (if (special-symbol? head) head (resolve-name env head))))))

  ;;§§ Phase 1: parse

  (defn- parse-stages
    "Normalises the forms into stages: `{:step form}`, or `{:test test :step
     form}` for the cond family. After this, no phase cares which family it is
     in."
    [cfg forms]
    (if (= :cond (:glue cfg))
      (do (when (odd? (count forms))
            (fail "Expected test/form pairs" forms))
          (mapv (fn [[test step]] {:test test :step step}) (partition 2 forms)))
      (mapv (fn [step] {:step step}) forms)))

  ;;§§ Phase 2: make `$` explicit

  (defn- insert-arg
    "`(g a b)` becomes `(g $ a b)` or `(g a b $)`."
    [{:keys [pos]} form]
    (let [[head & args] form]
      (with-meta (cons head (if (= pos :first)
                              (cons $sym args)
                              (concat args [$sym])))
        (meta form))))

  (def ^:private fn-makers
    "The macros that make a function, other than the special form `fn*`."
    #{`fn `fn->$ `fn->>$ `fn+>$ `fn+>>$})

  (defn- fn-form?
    "Is `form` a form that makes a function: `fn`, `fn*` (as `#(...)` is),
     or one of our `fn->$` macros?"
    [env form]
    (and (seq? form)
         (let [head (first form)]
           (or (= 'fn* head)
               (contains? fn-makers (resolve-name env head))))))

  (defn- explicitize
    "Rewrites a step so that it names the previous value, `$`. The first rule
     that matches wins, and the order matters:

     * structural form: thread into its bodies (+ macros only). This comes first
       so that a `$` in a binding or test doesn't make the macro treat `let` or
       `if` as an ordinary call.
     * integer: `(nth $ n)`. This comes before the default, which would produce
       the uncallable `(3 $)`, and it is `nth` in both directions: `->>` must
       not produce `(nth 3 coll)`.
     * mentions `$`: used as written.
     * a form that makes a function (see `fn-form?`): a call, `((fn ...) $)`.
       Inserting `$` would break the form, or make it a function that returns
       `$`, or that has `$` as a step. The `$` inside an `fn->$` form is its
       own, so such a form is always called.
     * other list: insert `$` as first or last argument.
     * anything else: a call, `(f $)`."
    [cfg step]
    (let [env (:env cfg)
          rule (when (:structural? cfg) (structural-rule env step))]
      (cond
        rule (rule cfg step)
        (integer? step) `(nth ~$sym ~step)
        (mentions-$? env step) step
        (fn-form? env step) (list step $sym)
        (seq? step) (insert-arg cfg step)
        :else (list step $sym))))

  ;;§§ Phase 3: fuse runs of transducer calls

  (defn- registered-call
    "If `step` has the form `(f arg* $)` and `registry` holds `f` with an arity
     that matches `(count arg*)`, describes the call: the head, the args, the
     registry info, and whether the args mention `$`."
    [env registry step]
    (when (and (seq? step) (next step) (= $sym (last step)))
      (let [[head & more] step
            args (butlast more)
            info (lookup env registry head)]
        (when (and info (contains? (:arities info) (count args)))
          {:head head
           :args args
           :info info
           :uses-$? (boolean (some #(mentions-$? env %) args))}))))

  (defn- xf-call
    "A call to a registered transducer constructor, with its transducer form
     `(f arg*)`."
    [env step]
    (when-let [call (registered-call env transducers step)]
      (assoc call :xf (cons (:head call) (:args call)))))

  (defn- consumer-call [env step]
    (registered-call env consumers step))

  (defn- continues-run?
    "A call whose own arguments mention `$` may start a run but not continue
     one. Inside a fused `(sequence (comp ...) $)`, `$` is the input of the
     whole run, not the output of the previous step."
    [run call]
    (and call (:call (peek run)) (not (:uses-$? call))))

  (defn- absorbed-by?
    "A consumer takes over a run under the same condition: its own arguments
     must not mention `$`. Every transducer in the run must also be happy with a
     consumer other than `sequence`."
    [run consumer]
    (and consumer
         (:call (peek run))
         (not (:uses-$? consumer))
         (every? #(:absorbable? (:info (:call %))) run)))

  (defn- group-runs
    "Groups stages into runs of consecutive transducer calls, each possibly
     ended by a consumer. Every other stage is a group of its own."
    [env stages]
    (reduce (fn [groups stage]
              (let [call (xf-call env (:step stage))
                    consumer (when-not call (consumer-call env (:step stage)))
                    stage (assoc stage :call call :consumer consumer)
                    run (peek groups)]
                (if (or (continues-run? run call) (absorbed-by? run consumer))
                  (conj (pop groups) (conj run stage))
                  (conj groups [stage]))))
            []
            stages))

  (defn- absorb
    "Replaces the final `$` of the consumer call `step` with an eduction of the
     run's transducers over `$`, so `(mapv f $)` becomes
     `(mapv f (eduction xf... $))`."
    [step xfs]
    (with-meta (apply list (concat (butlast step) [`(eduction ~@xfs ~$sym)]))
      (meta step)))

  (defn- fuse-group [group]
    (let [stage (first group)
          consumer (peek group)
          absorbed? (and (next group) (:consumer consumer))
          xfs (map (comp :xf :call) (if absorbed? (pop group) group))]
      (cond
        ;; A run followed by a consumer becomes one call to the consumer.
        absorbed?
        {:step (absorb (:step consumer) xfs)}

        ;; Two or more calls become one transducer.
        (next group)
        {:step `(sequence (comp ~@xfs) ~$sym)}

        ;; A lone call without a collection arity cannot stay as written.
        (and (:call stage) (not (:coll-arity? (:info (:call stage)))))
        {:step `(sequence ~(first xfs) ~$sym)}

        :else
        (dissoc stage :call :consumer))))

  (defn- fuse-transducers
    "Does nothing for the cond family: each stage has its own test."
    [cfg stages]
    (if (= :cond (:glue cfg))
      stages
      (mapv fuse-group (group-runs (:env cfg) stages))))

  ;;§§ Phase 4: emit

  (defn- glue
    "The right-hand side of the binding of `$` for one stage."
    [cfg {:keys [test step]}]
    (case (:glue cfg)
      :plain step
      :some `(if (nil? ~$sym) nil ~step)
      :cond `(if ~test ~step ~$sym)))

  (defn- emit
    "Builds the `let`. In a nested pipeline `init` is `$` itself, so the `let`
     needs no initial binding, and with at most one stage no `let` at all."
    [cfg init stages]
    (let [steps (map #(glue cfg %) stages)
          nested? (= init $sym)]
      (cond
        (and nested? (empty? steps)) $sym
        (and nested? (not (next steps))) (first steps)
        :else `(let [~@(when-not nested? [$sym init])
                     ~@(mapcat #(vector $sym %) steps)]
                 ~$sym))))

  ;;§§ The whole thing

  (defn- expand
    "Expands a threading form. `init` is the first argument of the macro and
     `forms` are the rest. `cfg` is a map with these keys:

     * `:pos`: `:first` or `:last`, where a plain form gets the value.
     * `:glue`: `:plain`, `:some` or `:cond`.
     * `:structural?`: whether to thread into `let`, `if`, `when`, `cond`, `try`
       and the like.
     * `:env`: the `&env` of the macro, for resolving symbols."
    [cfg init forms]
    (->> forms
      (parse-stages cfg)
      (mapv #(update % :step (partial explicitize cfg)))
      (fuse-transducers cfg)
      (emit cfg init)))

  (defn- expand-fn
    "Expands a `fn` macro: a function of one argument, which is named `$`. `cfg`
     is as for `expand`."
    [cfg body]
    `(fn [~$sym] ~(expand cfg $sym body)))

  ;;§§ The macros

  (defn- wrap
    "Breaks `text` into a vector of lines of at most `width` characters."
    [text width]
    (reduce (fn [lines word]
              (let [line (peek lines)]
                (if (and line (<= (+ (count line) 1 (count word)) width))
                  (conj (pop lines) (str line " " word))
                  (conj lines word))))
            []
            (str/split text #"\s+")))

  (defn- paragraph [text]
    (str/join "\n" (wrap text 76)))

  (defn- bullet [text]
    (str "* " (str/join "\n  " (wrap text 74))))

  (defn- arrow
    "The arrow part of a macro's name, like `->>` or `+>`."
    [structural? pos]
    (str (if structural? "+>" "->") (when (= pos :last) ">")))

  (defn- structural-forms []
    (->> (keys structural-rules)
      (map name)
      sort
      (map #(str "`" % "`"))
      (str/join ", ")))

  (defn- threader-doc [{:keys [pos glue structural?]}]
    (let [last? (= pos :last)
          core (str (case glue :plain "" :some "some" :cond "cond")
                    (if last? "->>" "->"))]
      (str
       (paragraph (str "Like `" core "`, with these differences:"))
       "\n\n"
       (str/join
        "\n"
        (remove
         nil?
         [(bullet (str "`$`: a form that contains `$` is used as written, with"
                       " `$` bound to the previous value, as with `as->`. Any"
                       " other form gets the previous value as its "
                       (if last? "last" "first")
                       " argument. A bare symbol or keyword is called with"
                       " it, and so is a form that makes a function: `fn`,"
                       " `fn*` (like `#(...)`), `fn->$`, `fn->>$`, `fn+>$` or"
                       " `fn+>>$`."))
          (bullet "Numbers: an integer `n` stands for `(nth $ n)`.")
          (when-not (= glue :cond)
            (bullet (str "Fusion: consecutive calls to transducers registered"
                         " with `register-transducer!` become one `(sequence"
                         " (comp ...) $)`. A consumer registered with"
                         " `register-consumer!` right after them, like"
                         " `mapv`, `vec` or `into`, takes them as an"
                         " `eduction` instead, so no lazy seq is built. Items"
                         " pass through all the fused steps one at a time, so"
                         " side effects interleave differently from a chain"
                         " of lazy seqs.")))
          (case glue
            :plain nil
            :some (bullet (str "nil: a nil value ends the pipeline and is"
                               " returned, as in `some->`."))
            :cond (bullet (str "Tests: forms come in test/form pairs. A form"
                               " runs only if its test is truthy, and `$` in a"
                               " test is the current value. There is no fusion,"
                               " since every form has its own test.")))
          (when structural?
            (bullet (str "Structure: " (structural-forms) " are not called with"
                         " `$`. Instead `$` is threaded into their bodies and"
                         " branches. Tests, bindings and the expressions of"
                         " `case`, `condp`, `condp*` and `condf` are left"
                         " alone, and see the incoming `$`. A body is a"
                         " pipeline, and a branch is a single step. A missing"
                         " else branch, or a `cond`, `case`, `condp`, `condp*`"
                         " or `condf` that has no matching clause, leaves the"
                         " value as it is. A `catch` body starts"
                         " from the incoming `$`, and `finally` is left"
                         " alone.")))])))))

  (defn- fn-threader-doc [structural? pos]
    (str
     (paragraph (str "`(" (str "fn" (arrow structural? pos) "$") " body...)`"
                     " is like"
                     " `(fn [x] (" (arrow structural? pos) "$ x ~@body))`."))
     "\n\n"
     (paragraph (str "The argument is named `$`, so a form can use it"
                     " directly. Inside another threading macro, this `$`"
                     " shadows the outer one, as in any nested threading"
                     " macro. To use the outer value, bind it to a local"
                     " first."))))

  (defmacro ^:private def-threaders
    "Defines the twelve threading macros, `->$`, `->>$`, `+>$`, `+>>$` and the
     same four with a `some` and a `cond` prefix, and the four `fn` macros,
     `fn->$`, `fn->>$`, `fn+>$` and `fn+>>$`."
    []
    `(do
       ~@(for [[glue prefix] [[:plain ""] [:some "some"] [:cond "cond"]]
               structural? [false true]
               pos [:first :last]
               :let [cfg {:pos pos :glue glue :structural? structural?}
                     sym (symbol (str prefix (arrow structural? pos) "$"))]]
           `(defmacro ~(vary-meta sym assoc ::outer-args 1)
              ~(threader-doc cfg)
              [~'x & ~'forms]
              (expand (assoc ~cfg :env ~'&env) ~'x ~'forms)))
       ~@(for [structural? [false true]
               pos [:first :last]
               :let [cfg {:pos pos :glue :plain :structural? structural?}
                     sym (symbol (str "fn" (arrow structural? pos) "$"))]]
           `(defmacro ~(vary-meta sym assoc ::outer-args 0)
              ~(fn-threader-doc structural? pos)
              [~'& ~'body]
              (expand-fn (assoc ~cfg :env ~'&env) ~'body)))))

  (def-threaders))

;;§ General

#?(:clj
   (defn reload-deps
     "Adds the libs in `deps.edn` that are not yet on the classpath, with
      `clojure.repl.deps/sync-deps`. Meant to be called from a REPL."
     []
     ;; Resolved here, so that requiring this namespace does not load the
     ;; REPL machinery.
     ((requiring-resolve 'clojure.repl.deps/sync-deps))))

(defalias invert-map set/map-invert)

(defalias postwalk walk/postwalk)

(defalias prewalk walk/prewalk)

(defalias parse-float parse-double)

(defalias parse-int parse-long)

(defn tree-seq-post
  "Like `tree-seq`, but the children come first."
  [branch? children root]
  (let [walk (fn walk [node]
               (lazy-cat
                (when (branch? node)
                  (mapcat walk (children node)))
                [node]))]
    (walk root)))

(def empty-queue
  #?(:clj clojure.lang.PersistentQueue/EMPTY
     :cljs cljs.core/PersistentQueue.EMPTY))

(defn transduce*
  "Like `transduce`, but can take more than one collection, in which case
   `xform` must accept that many values per step, as `map` does, and
   `init` is required. With more than one collection, it stops at the end
   of the shortest one."
  ([xform f coll] (transduce xform f coll))
  ([xform f init coll] (transduce xform f init coll))
  ([xform f init coll & more]
   (let [rf (xform f)]
     (loop [ret init
            seqs (mapv seq (cons coll more))]
       (if (every? some? seqs)
         (let [ret (apply rf ret (map first seqs))]
           (if (reduced? ret)
             (rf @ret)
             (recur ret (mapv next seqs))))
         (rf ret))))))

(defn- editable? [coll]
  #?(:clj (instance? clojure.lang.IEditableCollection coll)
     :cljs (satisfies? IEditableCollection coll)))

(defn into*
  "Like `into`, but can take more than one collection, in which case
   `xform` must accept that many values per step, as `map` does. The
   result has the metadata of `to`."
  ([] [])
  ([to] to)
  ([to from] (into to from))
  ([to xform from] (into to xform from))
  ([to xform from & more]
   (if (editable? to)
     (with-meta (persistent! (apply transduce* xform conj! (transient to)
                                    from more))
       (meta to))
     (apply transduce* xform conj to from more))))

(defn empty*
  "Like `clojure.core/empty`, but returns an empty vector for map entries
   (where `empty` returns nil), so that they can be rebuilt with `conj`."
  [coll]
  (if (map-entry? coll) [] (empty coll)))

#?(:clj
   (defn array?
     "Returns `true` if `x` is a Java array."
     [x]
     (and (some? x) (.isArray (class x)))))

(let [reducer (fn [walker f state tree]
                (reduce
                 (fn [[state replacement] node]
                   (let [[state* node*] (walker f state node)]
                     [state* (conj replacement node*)]))
                 ;; A record can't be emptied, but it can be conjed onto.
                 [state (if (record? tree) tree (empty* tree))]
                 tree))
      ;; The nodes of a seq were conjed onto the front of a list, so they
      ;; are in reverse order. `into` reverses them back, and `empty` keeps
      ;; the metadata.
      fix-order (fn [t] (if (seq? t) (into (empty t) t) t))]
  (defn postwalk-with-state
    "Like `clojure.walk/postwalk` except `f` takes two args, a state and a
     tree, and should output a new state and a new tree. As the tree is
     walked, each time `f` is called the last state is passed to it.
     `state` is the initial state. Returns [final-state new-tree]."
    [f state tree]
    (if (coll? tree)
      (let [[s t] (reducer postwalk-with-state f state tree)]
        (f s (fix-order t)))
      (f state tree)))
  (defn prewalk-with-state
    "Like `clojure.walk/prewalk` except `f` takes two args, a state and a
     tree, and should output a new state and a new tree. As the tree is
     walked, each time `f` is called the last state is passed to it.
     `state` is the initial state. Returns [final-state new-tree]."
    [f state tree]
    (let [[new-state new-tree] (f state tree)]
      (if (coll? new-tree)
        (let [[s t] (reducer prewalk-with-state f new-state new-tree)]
          [s (fix-order t)])
        [new-state new-tree]))))

(defn pcomp
  "Like `clojure.core/comp`, but if an argument is a vector with `ifn?`
   elements, then applies `juxt` on the collection, and applies the next
   (left) function to the result. Example: ((pcomp + [inc dec]) 2) is
   essentially (+ (inc 2) (dec 2)). A vector can, of course, be used as
   a function itself, so if you want to use a vector (that has `ifn?`
   elements) as a function you can wrap it in another vector."
  ([] identity)
  ([f] (if (and (vector? f) (every? ifn? f))
         (apply juxt f)
         f))
  ([f g & hs]
   (let [pcomp2 (fn [f g]
                  (let [v (and (vector? g) (every? ifn? g))
                        g (if v (apply juxt g) g)
                        f (if v #(apply f %) f)]
                    (fn
                      ([] (f (g)))
                      ([x] (f (g x)))
                      ([x y] (f (g x y)))
                      ([x y z] (f (g x y z)))
                      ([x y z & args] (f (apply g x y z args))))))]
     (reduce pcomp2 (pcomp f) (list* g hs)))))

(defn one?
  "Returns true if num is one, else false."
  [num]
  (== 1 num))

(defn scalar?
  "The complement of `coll?`."
  [x]
  (not (coll? x)))

(deftime
  (defmacro condp*
    "Like `condp` but the predicate takes the arguments in the reverse
     order."
    {:style/indent 2}
    [pred & args]
    `(condp (flip ~pred) ~@args)))

(defn ffilter
  "Like (first (filter `pred` `coll`))."
  [pred coll]
  (first (filter pred coll)))

(defn fmap
  "Applies `f` to the vals in `m` and returns a map with the same keys. If
   `colls` are provided, applies `f` to the vals in `m` and the items from
   `colls` in parallel, as with `clojure.core/map`, but keep in mind that the
   order of the map elements is unreliable. With one collection this is
   `update-vals`, so the metadata of `m` is kept, and so is its type if it is
   a hash map, an array map or a vector. With more collections the result is
   a new hash map."
  ([f m] (update-vals m f))
  ([f m & colls] (zipmap (keys m) (apply map f (vals m) colls))))

(defn kmap
  "Applies `f` to the keys in `m` and returns a map. If `colls` are
   provided, applies `f` to the keys in `m` and the items from `colls` in
   parallel, as with `clojure.core/map`, but keep in mind that the order
   of the map elements is unreliable."
  ([f m] (update-keys m f))
  ([f m & colls] (zipmap (apply map f (keys m) colls) (vals m))))

(defn map-with-state
  "Maps f over coll, threading state through the applications. f should
   be a function of [state item], and return the new state and new item.
   Returns [new-state mapped-coll]."
  [f state coll]
  (let [[state acc] (reduce (fn [[state acc] x]
                              (let [[state x*] (f state x)]
                                [state (conj! acc x*)]))
                            [state (transient [])]
                            coll)]
    [state (persistent! acc)]))

(defn fmap-with-state
  "Maps `f` over the values of `m`, threading state through the
   applications. `f` should be a function of [state item], and return the
   new state and new item. Returns [new-state new-m], where `new-m` is a
   hash map."
  [f state m]
  (let [[state vals*] (map-with-state f state (vals m))]
    [state (zipmap (keys m) vals*)]))

(defn keeps
  "Like `keep`, but can take more than one coll, similar to `map`."
  ([f] (keep f))
  ([f coll] (keep f coll))
  ([f coll & colls] (apply sequence (comp (map f) (remove nil?)) coll colls)))

(defn keepcat
  "Like `mapcat`, but discards the nils in the collections that `f`
   returns, the way `keep` discards nil results. Thus `f` should return
   a collection (or nil). Can take more than one coll, as with `map`.
   Returns a transducer when no collections are provided."
  ([f] (comp (mapcat f) (remove nil?)))
  ([f & colls]
   (remove nil? (apply mapcat f colls))))

(defn flatten-all
  "Like `flatten`, but also flattens sets and maps."
  [x]
  (remove coll? (tree-seq coll? seq x)))

(defn flatten-more
  "Like `flatten`, but also flattens sets."
  [x]
  (let [pred (some-fn sequential? set?)]
    (remove pred (tree-seq pred seq x))))

(defn indexed
  "Returns ([0 a] [1 b] ...) for input (a b ...)."
  [coll]
  (map-indexed vector coll))

(let [t (fn [f]
          #(try (f %)
             (catch #?(:clj Exception :cljs :default) _ %)))]
  (defn postwalk*
    "Like `clojure.walk/postwalk` but when `f` throws an error, `f` instead
     acts like `identity`."
    [f form]
    (walk/postwalk (t f) form))
  (defn prewalk*
    "Like `clojure.walk/prewalk` but when `f` throws an error, `f` instead
     acts like `identity`."
    [f form]
    (walk/prewalk (t f) form)))

(defn cond-postwalk
  "Like `clojure.walk/postwalk` but only applies `f` to elements
   that satisfy `pred`."
  [pred f form]
  (walk/postwalk (fn [x] (if (pred x) (f x) x))
                 form))

(defn cond-prewalk
  "Like `clojure.walk/prewalk` but only applies `f` to elements
   that satisfy `pred`."
  [pred f form]
  (walk/prewalk (fn [x] (if (pred x) (f x) x))
                form))

(defn removev
  "Returns a vector of the items in `coll` for which (`pred` item) returns
   logical false."
  [pred coll]
  (filterv (complement pred) coll))

(defn maps
  "Like mapv, but returns a set."
  ([f coll]
   (into #{} (map f) coll))
  ([f c1 c2]
   (into #{} (map f c1 c2)))
  ([f c1 c2 & more]
   (into #{} (apply map f c1 c2 more))))

(defn filters
  "Returns a set of the items in `coll` for which (`pred` item) returns
   logical true."
  [pred coll]
  (into #{} (filter pred) coll))

(defn removes
  "Returns a set of the items in `coll` for which (`pred` item) returns
   logical false."
  [pred coll]
  (into #{} (remove pred) coll))

(defn mapcatv
  "Like `mapcat`, but returns a vector."
  ([f coll]
   (into [] (mapcat f) coll))
  ([f coll & more]
   (apply into* [] (mapcat f) coll more)))

(defn mapcats
  "Like `mapcat`, but returns a set."
  ([f coll]
   (into #{} (mapcat f) coll))
  ([f coll & more]
   (apply into* #{} (mapcat f) coll more)))

(defn zip
  "Returns a lazy sequence of vectors, where the i:th vector contains the
   i:th elements of the arguments, in the order the arguments were
   given."
  ([coll] (map vector coll))
  ([coll1 coll2] (map vector coll1 coll2))
  ([coll1 coll2 & more]
   (apply map vector coll1 coll2 more)))

(defn zipv
  "Returns a vector of vectors, where the i:th vector contains the
   i:th elements of the arguments, in the order the arguments were
   given."
  ([coll] (mapv vector coll))
  ([coll1 coll2] (mapv vector coll1 coll2))
  ([coll1 coll2 & more]
   (apply mapv vector coll1 coll2 more)))

(defn zips
  "Returns a set of vectors, where the i:th vector contains the
   i:th elements of the arguments, in the order the arguments were
   given."
  ([coll] (maps vector coll))
  ([coll1 coll2] (maps vector coll1 coll2))
  ([coll1 coll2 & more]
   (apply maps vector coll1 coll2 more)))

(defn keysv
  "Returns a vector of the keys of `m`."
  [m]
  (into [] (map key) m))

(defn valsv
  "Returns a vector of the values of `m`."
  [m]
  (into [] (map val) m))

(defn keyss
  "Returns a set of the keys of `m`."
  [m]
  (into #{} (map key) m))

(defn valss
  "Returns a set of the values of `m`."
  [m]
  (into #{} (map val) m))

(defn iterate-some
  "Like `iterate`, but stops when `f` returns nil."
  [f x]
  (take-while some? (iterate f x)))

(defn pair-cycle
  "Returns ((n1 n2) (n2 n3) ... (nn n1)) for input (n1 n2 ... nn)."
  [coll]
  (take (count coll) (partition 2 1 (cycle coll))))

(defn takes
  "Like `take`, but the first argument is a seq of numbers. Returns a seq
   of seqs of elements from `coll`."
  [[n & ns] coll]
  (lazy-seq
   (when n
     (cons (take n coll)
           (takes ns (drop n coll))))))

(defn take-while-pairs
  "Returns a lazy sequence of successive items from `coll` while (`pred`
   previous-item item) returns true. The returned sequence will have at
   least one item if `coll` is not empty. If `keyfn` is provided,
   `keyfn` is applied to the items before using `pred`."
  ([pred coll]
   (lazy-seq
    (when-let [[a b :as s] (seq coll)]
      (if (and (next s) (pred a b))
        (cons a (take-while-pairs pred (rest s)))
        (list a)))))
  ([keyfn pred coll]
   (take-while-pairs #(pred (keyfn %) (keyfn %2)) coll)))

(defn- interleave-runs
  "Returns the lengths of runs of elements from seq-a if one were to
   interleave seq-a with seq-b as evenly as possible, given that seq-a
   has length `a` and seq-b has length `b`, `a` >= `b`. The imagined
   interleaving starts with a run of elements from seq-a."
  [a b]
  (let [ib (inc b)
        n (quot a ib)
        left (rem a ib)]
    (concat (repeat left (inc n))
            (repeat (- ib left) n))))

(defn uneven-interleave
  "Interleaves the two given sequences, which may be of different lengths,
   as evenly as possible."
  [s1 s2]
  (letfn [(interleave* [s1 s2 rs]
            (when (seq s1)
              (lazy-cat
               (take (first rs) s1)
               (take 1 s2)
               (interleave* (drop (first rs) s1) (rest s2) (rest rs)))))]
    (if (< (count s1) (count s2))
      (uneven-interleave s2 s1)
      (interleave* s1 s2 (interleave-runs (count s1) (count s2))))))

(impl/make-v-and-str-fns
    [filterv
     keysv
     mapcatv
     mapv
     removev
     valsv
     zipv]
  butlast
  concat
  cons
  dedupe
  distinct
  drop
  drop-last
  drop-while
  filter
  flatten
  flatten-all
  flatten-more
  indexed
  interleave
  interpose
  iterate-some
  keep
  keeps
  keys
  map
  map-indexed
  mapcat
  pair-cycle
  range
  remove
  repeat
  replace
  rest
  reverse
  reductions
  shuffle
  sort
  sort-by
  take
  take-last
  take-nth
  take-while
  take-while-pairs
  uneven-interleave
  vals
  zip)

(defn repeatedlyv
  "Like `repeatedly`, but returns a vector."
  [n f]
  (vec (repeatedly n f)))

(defn nextv
  "Returns (vec (next coll)) if (next coll) is not nil, else nil."
  [coll]
  (some-> (next coll) vec))

(defn transpose
  "Transposes `matrix`. `matrix` can be any collection of collections.
   Returns [] if `matrix` is empty."
  [matrix]
  (if (seq matrix) (apply zipv matrix) []))

(defn- match-bounds
  "The `[start end]` of each match of `re` in `s`, from left to right."
  [re s]
  #?(:clj
     (let [m (re-matcher re s)]
       (loop [acc []]
         (if (.find m)
           (recur (conj acc [(.start m) (.end m)]))
           acc)))
     :cljs
     (let [flags (str/replace (.-flags re) "g" "")
           re (js/RegExp. (.-source re) (str "g" flags))]
       (loop [acc []]
         (if-let [m (.exec re s)]
           (let [start (.-index m)
                 end (+ start (count (aget m 0)))]
             ;; `exec` would find a zero-width match again and again.
             (when (= start end)
               (set! (.-lastIndex re) (inc end)))
             (recur (conj acc [start end])))
           acc)))))

(defn splitr
  "Like `clojure.string/split`, but with a positive `limit` it splits from
   the right: at most `limit` parts are returned, and it is the leftmost
   separators that are left in place, inside the first part. Otherwise it is
   the same as `clojure.string/split`. Throws an exception if `re` matches
   zero-width strings, since then the parts and the separators don't line
   up."
  ([s re]
   (str/split s re))
  ([s re limit]
   (if (<= limit 0)
     (str/split s re limit)
     (let [bounds (match-bounds re s)
           _ (when (some (fn [[start end]] (= start end)) bounds)
               (throw (ex-info (str "splitr can't split on a regex that"
                                    " matches zero-width")
                               {:s s :re re})))
           ;; The separators that split, which are the rightmost ones.
           used (drop (- (count bounds) (dec limit)) bounds)
           starts (cons 0 (map second used))
           ends (concat (map first used) [(count s)])]
       (mapv #(subs s %1 %2) starts ends)))))

(letfn [(rec [parents-fn xs]
          (when-let [ps (seq (mapcat parents-fn xs))]
            (concat ps (rec parents-fn ps))))]
  (defn ancestors-list
    "Returns a list of `x` and the ancestors of `x` in `h`, starting with
     the immediate parents of `x`, then the parents of them, and so
     on. `h` must be a hierarchy and defaults to the global hierarchy."
    ([x] (cons x (rec parents [x])))
    ([h x] (cons x (rec #(parents h %) [x])))))

(defn dissoc-in
  "Dissociates the value from an associative structure `m` at the given
   path. If the last structure is a vector, `nil` will be associated with
   the index that should be dissociated. If the path does not lead to
   anything that can be dissociated, `m` is returned unchanged. Can take
   multiple path vectors to dissociate multiple values."
  ([m [k & ks]]
   (if ks
     (let [inner (get m k)]
       (if (associative? inner)
         (assoc m k (dissoc-in inner ks))
         m))
     (cond
       (map? m) (dissoc m k)
       (and (vector? m) (contains? m k)) (assoc m k nil)
       :else m)))
  ([m path & more]
   (reduce dissoc-in (dissoc-in m path) more)))

(defn assoc-ins
  "Like `assoc-in`, but can take more path-value pairs."
  ([m ks v] (assoc-in m ks v))
  ([m ks v & kvs]
   (when (odd? (count kvs))
     (throw (ex-info "assoc-ins takes pairs of a path and a value" {:kvs kvs})))
   (reduce (fn [m [ks v]] (assoc-in m ks v))
           (assoc-in m ks v)
           (partition 2 kvs))))

(defn move-in
  "Moves the value in an associative structure `m` at `from-path` (a
   sequence of keys) to `to-path` (a sequence of keys). If the paths are
   equal, `m` is returned unchanged."
  [m from-path to-path]
  (if (= from-path to-path)
    m
    (-> m
      (assoc-in to-path (get-in m from-path))
      (dissoc-in from-path))))

(defn move
  "Moves the value in an associative structure `m` at key `from` to key
   `to`. If the keys are equal, `m` is returned unchanged."
  [m from to]
  (if (= from to)
    m
    (-> m
      (assoc to (get m from))
      (dissoc from))))

(defn swap-in
  "Swaps the values in an associative structure `m` at `path1` and
   `path2` (sequences of keys)."
  [m path1 path2]
  (-> m
    (assoc-in path1 (get-in m path2))
    (assoc-in path2 (get-in m path1))))

(defn swap
  "Swaps the values at keys `k1` and `k2` in `m`."
  [m k1 k2]
  (-> m (assoc k1 (get m k2)) (assoc k2 (get m k1))))

(defn vector*
  "Like `list*`, but returns a vector."
  [& args]
  (apply apply vector args))

(defn reductions*
  "Like `reductions`, but without `init` it returns nil if `coll` is empty,
   instead of a seq of length 1. With `init` it is the same as
   `reductions`."
  ([f coll] (if (empty? coll) nil (reductions f coll)))
  ([f init coll] (reductions f init coll)))

(def reductionsr
  "Like `reductions`, but reduces from right to left. In the returned seq,
   the first element is the last reduction."
  (impl/reversed-reductions reductions))

(def reductionsr*
  "Like `reductions*`, but reduces from right to left. In the returned seq,
   the first element is the last reduction."
  (impl/reversed-reductions reductions*))

(defn indices-of
  "Returns the indices of the elements in `coll` that satisfy `pred`."
  [pred coll]
  (keep-indexed (fn [i item] (when (pred item) i)) coll))

(defn indices-of-x
  "Returns the indices of the elements in `coll` that equal `x`."
  [x coll]
  (keep-indexed (fn [i item] (when (= x item) i)) coll))

(defn first-index-of
  "Returns the index of the first item in `coll` that satisfies `pred`."
  [pred coll]
  (first (indices-of pred coll)))

(defn first-index-of-x
  "Returns the index of the first `x` in `coll`."
  [x coll]
  (first (indices-of-x x coll)))

(defn random-element
  "Picks one element of `elements` randomly. Returns nil if there are none."
  [elements]
  (when (seq elements)
    ;; seq because nth is not supported on maps and sets.
    (rand-nth (if (vector? elements) elements (seq elements)))))

(defn random-elements
  "Returns `ratio` of the elements in `elements`, randomly."
  [ratio elements]
  (takev (math/round (* ratio (count elements)))
         (shuffle (vec elements))))

(defn infinite-shuffle
  "Returns the concatenation of (shuffle `coll`) and (infinite-shuffle
   `coll`), or nil if `coll` is empty."
  [coll]
  (when (seq coll)
    (lazy-cat (shuffle coll) (infinite-shuffle coll))))

(defn infinite-random-seq
  "Returns a lazy seq of elements taken randomly from `coll`, or nil if
   `coll` is empty."
  [coll]
  (let [v (vec coll)
        n (count v)]
    (when (pos? n)
      (repeatedly #(nth v (rand-int n))))))

(defn- all-pairs* [f coll]
  (loop [pairs #{} left coll]
    (if-let [rst (next left)]
      (recur (into pairs (map #(f (first left) %)) rst) (rest left))
      pairs)))

(defn all-pairs
  "Returns a set of all possible pairs (vectors) of items in `coll`."
  [coll]
  (all-pairs* vector coll))

(defn all-set-pairs
  "Returns a set of all possible pairs (sets) of items in `coll`."
  [coll]
  (all-pairs* hash-set coll))

(defn call-times
  "Calls `f` on `args`, then again on the result, and so on, `n` times."
  [n f & args]
  (let [n (int n)]
    (if-not (pos? n)
      (first args)
      (loop [i (dec n) result (apply f args)]
        (if (zero? i)
          result
          (recur (dec i) (f result)))))))

(defn rec==
  "Returns true if the elements of two or more nested data structures are
   equal, and uses `==` if the elements are numbers. Sequential collections
   are compared by position and maps by key (the keys are looked up, so they
   are compared with `=`). Other collections are compared with `=`."
  ([_] true)
  ([x y]
   (cond
     (and (number? x) (number? y)) (== x y)
     (and (sequential? x) (sequential? y))
     (and (= (count x) (count y))
          (every? true? (map rec== x y)))
     (and (map? x) (map? y))
     (and (= (count x) (count y))
          (every? (fn [[k v]] (and (contains? y k) (rec== v (get y k)))) x))
     :else (= x y)))
  ([x y & more]
   (and (rec== x y) (apply rec== x more))))

(defn not==
  "The complement of `==`."
  [& args]
  (not (apply == args)))

(defn flip
  "Returns a new function that is like `f` but has the order of the first and
   second argument flipped."
  [f]
  (fn
    ([x y] (f y x))
    ([x y & more] (apply f y x more))))

(defn flips
  "Returns a new function that is like `f` but has the order of the arguments
   reversed."
  [f]
  (comp (partial apply f) reverse list))

(defn conjv
  "Like `conj`, but turns the collection into a vector first."
  ([] [])
  ([coll & args]
   (into (vec coll) args)))

(defn conj-some
  "Conjes `x` onto `coll` iff `x` is not nil."
  [coll x]
  (if (some? x) (conj coll x) coll))

(defn random-pick
  "Randomly picks a key in `chance-map`, where each value is the relative
   chance for the key. Returns nil if `chance-map` is empty."
  [chance-map]
  (when (seq chance-map)
    (let [total (apply + (vals chance-map))]
      (reduce (fn [left [k v]]
                (if (> left v)
                  (- left v)
                  (reduced k)))
              (rand total)
              chance-map))))

(defn chance
  "Returns true with the given probability."
  [probability]
  (< (rand) probability))

(defn random-string
  "Create a random URL and filename safe base64 encoded string with the
   given number of bytes of randomness. If no argument is given, defaults
   to 16 bytes. In ClojureScript it needs `crypto.getRandomValues`, which
   browsers and Node 19+ have."
  ([] (random-string 16))
  ([random-bytes]
   #?(:clj
      (let [bytes (byte-array random-bytes)]
        (.nextBytes (java.security.SecureRandom.) bytes)
        (-> (java.util.Base64/getUrlEncoder)
          (.withoutPadding)
          (.encodeToString bytes)))
      :cljs
      (let [bytes (js/Uint8Array. random-bytes)]
        (.getRandomValues js/crypto bytes)
        (-> (js/btoa (.apply (.-fromCharCode js/String) nil bytes))
          (str/replace "+" "-")
          (str/replace "/" "_")
          (str/replace #"=+$" ""))))))

(defn- empty-map
  "An empty map to collect results in, of the same type as `m` and with its
   metadata. It is a hash map if `m` is nil or a record, which can't be
   emptied."
  [m]
  (if (or (nil? m) (record? m)) {} (empty m)))

(defn filter-vals
  "Returns a new map that is `m` with only the entries whose values
   satisfy `pred`. The new map has the type and the metadata of `m`."
  [pred m]
  (into (empty-map m) (filter (comp pred val)) m))

(defn remove-vals
  "Removes entries from `m` (a map) where the value satisfies `pred`. The
   new map has the type and the metadata of `m`."
  [pred m]
  (into (empty-map m) (remove (comp pred val)) m))

(defn remove-map-nils
  "Removes the entries from `m` that have the value `nil`."
  [m]
  (remove-vals nil? m))

(defn domap
  "Like `map`, but also calls `doall` on the result."
  [& args]
  (doall (apply map args)))

(defn runmap
  "Like `map`, but also calls `dorun` on the result."
  [& args]
  (dorun (apply map args)))

;; `s/walker` does not walk down into a match, so the two paths below are
;; recursive. `s/continue-then-stay` transforms the children of a match
;; first, then the match itself, so the inner collections are already
;; vectors when the outer one is turned into a vector.

(def ^:private seqs-down
  (s/recursive-path [] p
    (s/cond-path seq? (s/continue-then-stay s/ALL p)
                 coll? [s/ALL p])))

(def ^:private colls-down
  (s/recursive-path [] p
    (s/cond-path coll? (s/continue-then-stay s/ALL p))))

(defn vectorize
  "Turns all sequences in `form`, at any depth, into vectors. Other
   collections are kept, but any sequences inside them are turned into
   vectors."
  [form]
  (s/transform seqs-down vec form))

(defn vectorize-all
  "Turns all collections in `form`, at any depth, into vectors. A map
   becomes a vector of its entries, which are also vectors."
  [form]
  (s/transform colls-down vec form))

(defn reject-indices
  "Returns a vector that is like `coll` but with the elements at `indices`
   removed."
  [coll indices]
  (let [iset (set indices)]
    (into []
          (comp (map-indexed vector)
                (remove #(contains? iset (first %)))
                (map second))
          coll)))

(defn reject-keys
  "Removes the keys in `keyseq` from `m`."
  [m keyseq]
  (apply dissoc m keyseq))

(defalias rename-keys set/rename-keys)

(defn select-random-keys
  "Returns a map with `num` mappings from `m`, selected randomly."
  [m num]
  (select-keys m (take num (shuffle (vec (keys m))))))

(defn keys-of-val
  "Returns a set of the keys in `m` that map to `v`."
  [m v]
  (into #{} (comp (filter #(= (val %) v)) (map key)) m))

(defn derive-many
  "Derive all elements of `coll` from `parent` in hierarchy `h`, or the
   global hierarchy if `h` is not provided."
  ([coll parent] (runmap #(derive % parent) coll))
  ([h coll parent]
   (reduce (fn [h elem] (derive h elem parent))
           h coll)))

(defn fdefault
  "Takes a function `f` and a default value `default`, and returns a
   function that is like `f` but returns `default` when `f` returns nil."
  [f default]
  (fn [& args]
    (let [r (apply f args)]
      (if (nil? r)
        default
        r))))

(defn first-some
  "Returns the first non-nil element of `coll`."
  [coll]
  (first (remove nil? coll)))

(defn +some
  "Like `+`, but ignores nil arguments."
  [& args]
  (apply + (remove nil? args)))

(defn *some
  "Like `*`, but ignores nil arguments."
  [& args]
  (apply * (remove nil? args)))

(defn difference
  "Like `set/difference`, but works for arguments that are not sets."
  [& colls]
  (apply set/difference (map set colls)))

(defn union
  "Like `set/union`, but works for arguments that are not sets."
  [& colls]
  (apply set/union (map set colls)))

(defn intersection
  "Like `set/intersection`, but works for arguments that are not sets."
  [& colls]
  (apply set/intersection (map set colls)))

(defn some-multiarg-fn
  "Returns a function f that returns the first logical true value of
   applying the given functions `fs`, in order, to the args of f. Short
   circuits like `some`."
  [& fs]
  (fn [& args]
    (some #(apply % args) fs)))

(defn every-multiarg-pred
  "Returns a function f that applies the given predicates `ps`, in order,
   to the args of f and returns false if any of them returns logical
   false, otherwise returns true. Short circuits like `every?`."
  [& ps]
  (fn [& args]
    (every? #(apply % args) ps)))

(defn some-in
  "Like (some identity `coll`)."
  [coll]
  (some identity coll))

(defn every-in?
  "Like (every? identity `coll`)."
  [coll]
  (every? identity coll))

(defn bfs-waves
  "Returns a lazy sequence of the waves of successors in a breadth-first
   search from `start` using the given function `successors-fn` to generate
   the successors of a node. Each wave is a set of the nodes that are first
   reached at that step, and the first wave is #{`start`}."
  [start successors-fn]
  (lazy-seq
   (letfn [(bfs* [prevs visited]
             (lazy-seq
              (let [ss (set (remove #(contains? visited %)
                                    (mapcat successors-fn prevs)))]
                (if (seq ss)
                  (cons ss (bfs* ss (set/union visited ss)))))))]
     (cons #{start} (bfs* #{start} #{start})))))

(defn bfs
  "Returns a lazy sequence of nodes in a breadth-first search from `start`
   using the given function `successors-fn` to generate the successors of a
   node. Nodes at the same distance from `start` come in no particular order,
   since each wave is a set."
  [start successors-fn]
  (apply concat (bfs-waves start successors-fn)))

(defn dfs
  "Returns a lazy sequence of nodes in a depth-first search from `start`
   using the given function `successors-fn` to generate the successors of a
   node. Each node is returned once, before its successors. `successors-fn`
   must return finite collections."
  [start successors-fn]
  (letfn [(dfs* [stack visited]
            (lazy-seq
             (loop [stack stack]
               (when (seq stack)
                 (let [node (peek stack)
                       stack (pop stack)]
                   (if (contains? visited node)
                     (recur stack)
                     (cons node
                           (dfs* (into stack (reverse (successors-fn node)))
                                 (conj visited node)))))))))]
    (dfs* [start] #{})))

(defn lazy-seq?
  "Returns `true` if `x` is a LazySeq."
  [x]
  (instance?
   #?(:cljs cljs.core/LazySeq
      :clj clojure.lang.LazySeq) x))

(defn partition-by-pairs
  "Partitions `coll` by applying `pred` to consecutive pairs of `coll`,
   and when `pred` returns false, split `coll` between those
   pairs. Returns a lazy sequence of partitions. If `keyfn` is provided,
   calls `keyfn` on the elements before using `pred`."
  ([pred coll]
   (lazy-seq
    (when-let [s (seq (take-while-pairs pred coll))]
      (cons s (partition-by-pairs pred (drop (count s) coll))))))
  ([keyfn pred coll]
   (partition-by-pairs #(pred (keyfn %) (keyfn %2)) coll)))

;; Combining other structures besides maps would be strange, then one
;; couldn't, for example, concat seqs that are values in map entries.
(defn merge-nested
  "Returns a map where each nested element at a position p (a path into
   the nested maps) is the result of (reduce `f` elements) on all the
   elements of all input maps that are in position p. Does not call
   `f` if there would only be one argument."
  [f & maps]
  (let [combine-entry (fn [m e]
                        (let [[k v] e]
                          (if (contains? m k)
                            (let [old (get m k)]
                              (if (or (nil? v)
                                      (and (map? v)
                                           (or (map? old) (nil? old))))
                                (assoc m k (merge-nested f old v))
                                (assoc m k (f old v))))
                            (assoc m k v))))
        combine2 (fn [m m2]
                   (reduce combine-entry m (seq m2)))]
    (when (seq maps)
      (reduce combine2 maps))))

(defn merge-nested-when
  "Returns a data structure where each nested element at a position p (a
   path into the nested data structures) is the result of (reduce `f`
   elements) on all the elements, of all the input data structures, that
   are in position p and satisfy `pred`. Considers maps and sequential
   data structures to be data structures to merge, but tests `pred`
   first, i.e. maps and sequential data structures can be merged with
   `f` if they satisfy `pred`. If only some elements (of all the data
   structures) satisfy `pred` at a position, all the elements that do
   not are discarded. If no elements (that are not maps or sequential)
   at a position p satisfy `pred`, the element of the last input data
   structure will be used at position p. If `pred` would throw an
   exception when used on an element, instead consider `pred`
   unsatisfied."
  [pred f & structs]
  (letfn [(pred* [x] (ignore-exception (pred x)))
          (merge-values [values]
            (if-let [sat (seq (filter pred* values))]
              (reduce f sat)
              (cond
                (every? map? values) (merge-maps values)
                (every? sequential? values) (merge-seqs values)
                :else (last values))))
          (merge-maps [maps]
            (reduce (fn [result k]
                      (assoc result k (merge-values
                                       (for [m maps :when (contains? m k)]
                                         (get m k)))))
                    (first maps)
                    (distinct (mapcat keys maps))))
          (merge-seqs [seqs]
            (let [vs (mapv vec seqs)
                  merged (mapv (fn [i]
                                 (merge-values
                                  (for [v vs :when (< i (count v))]
                                    (nth v i))))
                               (range (apply max (map count vs))))]
              (if (vector? (first seqs)) merged (apply list merged))))]
    (when (seq structs)
      (merge-values structs))))

(defn- map-paths
  "Returns a seq of [path value] items for each value nested inside `m`
   that is not a map."
  [m]
  (letfn [(paths* [prev-path x]
            (if (map? x)
              (mapcat (fn [[k v]]
                        (paths* (conj prev-path k) v))
                      x)
              [[prev-path x]]))]
    (paths* [] m)))

(defn combine
  "Returns a map where each element at a position p (a path into the map)
   is the result of (f x1 x2 ...) where x1, x2, etc. are values from the
   input maps at position p. Never considers a (nested) map to be a
   value, and instead always considers a map to be more nesting."
  [f & maps]
  (->> (mapcat map-paths maps)
    (group-by firstv)
    (fmap (fn [xs] (apply f (map secondv xs))))
    (reduce (fn [m [path v]] (assoc-in m path v)) {})))

(defn- struct-paths
  "Returns a seq of [path value] items for each value nested inside
   `structure` that satisfies `pred`."
  [pred structure]
  (letfn [(pred* [x] (ignore-exception (pred x)))
          (f [prev-path x] (mapcat (fn [[k v]]
                                     (paths* (conj prev-path k) v))
                                   x))
          (paths* [prev-path x]
            (cond
              (pred* x) [[prev-path x]]
              (map? x) (f prev-path x)
              (sequential? x) (f prev-path (indexed x))
              :else [[prev-path x]]))]
    (paths* [] structure)))

(defn- assoc-in*
  "Like `assoc-in`, but if the data structure being assoced in is a
   vector, and the key (index) does not exist in the vector, then pad
   the vector with nils before associng."
  [struct [k & ks] v]
  (let [struct* (if (vector? struct)
                  (vec (concat struct (repeat (- k (count struct)) nil)))
                  struct)]
    (if ks
      (assoc struct* k (assoc-in* (get struct* k) ks v))
      (assoc struct* k v))))

(defn- struct-kinds
  "Returns a data structure that is like `struct` but all maps and
   sequential collections have been emptied of everything that is not a
   map or seq. If any maps or sequential collections satisfies `pred`,
   they are also removed. The returned data structure will have vectors
   where `struct` had sequential collections."
  [pred struct]
  (letfn [(pred* [x] (ignore-exception (pred x)))]
    (when (and (not (pred* struct))
               ((some-fn map? sequential?) struct))
      (reduce (fn [st [path v]] (assoc-in* st [path] v))
              (if (map? struct) {} [])
              (->> (map (fn [[k v]]
                          (when-let [v* (struct-kinds pred v)]
                            [k v*]))
                        (if (sequential? struct) (indexed struct) struct))
                (remove nil?))))))

(defn combine-when
  "Returns a data structure where each nested element at a
   position p (a path into the data structure) is the result of
   (f x1 x2 ...) where x1, x2, etc. are values at position p that
   satisfy `pred` from the input data structures. Considers maps and
   sequential data structures to be data structures to combine, but
   tests `pred` first, i.e. maps and sequential data structures can be
   combined with `f` if they satisfy `pred`. If only some elements at a
   position in the input data structures satisfy `pred`, the ones that
   do not are discarded. If no elements (that are not maps or
   sequential) at a position satisfy `pred` then the last element will
   be included in the returned data structure. If `pred` would throw an
   exception when used on any element, it is instead considered
   unsatisfied."
  [pred f & structs]
  (letfn [(pred* [x] (ignore-exception (pred x)))]
    (->> (mapcat #(struct-paths pred %) structs)
      (group-by firstv)
      (fmap (fn [xs]
              (let [values (map secondv xs)]
                (if-let [s (seq (filter pred* values))]
                  (apply f s)
                  (last values)))))
      (reduce (fn [m [path v]]
                (assoc-in* m path v))
              (->> (map #(struct-kinds pred %) structs)
                (apply combine #(first %&)))))))

(defn current-time-ms
  "Returns the current time in ms."
  []
  #?(:cljs (.now js/Date)
     :clj (System/currentTimeMillis)))

#?(:clj
   (defn current-time-nanos
     "Returns the value (a long) of a high-resolution clock in ns. The
      clock has an arbitrary origin, so the value is only useful for
      measuring elapsed time."
     ^long
     []
     (System/nanoTime))
   :cljs
   (defn current-time-nanos
     "Returns the value (a double) of a high-resolution clock in ns. The
      clock has an arbitrary origin, so the value is only useful for
      measuring elapsed time."
     []
     (* 1e6 (.now js/performance))))

(defn current-time-secs
  "Returns the current time in seconds, as a double."
  []
  (/ (current-time-ms) 1000.0))

(defn unqualify-all
  "Returns `tree` but where every qualified symbol or keyword has been
   unqualified."
  [tree]
  (s/transform (codewalker* (some-fn qualified-symbol? qualified-keyword?))
               #((if (symbol? %) symbol keyword) (name %))
               tree))

(deftime
  (defmacro unqualify-syms
    "Returns `code` but where any occurrence of the symbols in `syms` has
     been unqualified."
    {:style/indent 1}
    [syms code]
    (impl/unqualify-syms* syms code))

  (defmacro while-let
    "Syntax: (while-let [form expr] body). Evaluate expr each iteration. If
     it's truthy, evaluate body, with form, which can be a destructuring,
     let-bound to the result of evaluating expr. Stops the first time expr is
     falsey."
    {:style/indent 1}
    [bindingvec & body]
    `(loop []
       (when-let ~bindingvec
         ~@body
         (recur))))

  (defmacro dotimes*
    "Like `dotimes`, but allows more than one binding, e.g.
     (dotimes* [i 5 j 6] body)."
    {:style/indent 1}
    [bindsvec & body]
    (if (> (count bindsvec) 2)
      `(dotimes ~(vec (take 2 bindsvec))
         (dotimes* ~(vec (drop 2 bindsvec))
           ~@body))
      `(dotimes ~bindsvec ~@body)))

  (defmacro make-map
    "Returns a map from keywords with the names of the symbols in `syms`
     to their values in the current context."
    {:style/indent 0}
    [& syms]
    (zipmap (map keyword syms) syms))

  (letfn [(cond*-clauses [[x :as s]]
            (when (seq s)
              (if (vector? x)
                (let [[cond-exp & then] x]
                  (cons cond-exp
                        (cons `(do ~@then) (cond*-clauses (rest s)))))
                (concat (take 2 s) (cond*-clauses (drop 2 s))))))]
    (defmacro cond*
      "Like `cond`, but each test-expr pair may, but doesn't have to, be
       wrapped in a vector for readability. The vector may have more than
       two elements, in which case everything but the first will be
       wrapped in a `do`."
      {:style/indent 0}
      [& args]
      `(cond ~@(cond*-clauses args))))

  (defmacro deftype-
    "Like `deftype`, but the constructor, ->`name`, will be private. In
     ClojureScript, where vars can't be altered at runtime, it is the same
     as `deftype`."
    {:style/indent [2 nil nil [:defn]]}
    [name & decls]
    (if (:ns &env)
      `(deftype ~name ~@decls)
      `(do (deftype ~name ~@decls)
           (alter-meta! (var ~(symbol (str "->" name))) assoc :private true)
           ~name)))

  (defmacro with-gensyms
    "Let binds the symbols in `syms` to gensyms around `body`."
    {:style/indent 1}
    [syms & body]
    `(let [~@(apply concat (for [sym syms]
                             [sym `(gensym ~(str sym))]))]
       ~@body)))

(deftime
  (defn- x!-sym? [sym x]
    (and (symbol? sym)
         (> (count (str sym)) 2)
         (str/starts-with? (str sym) (str x "!"))))

  (defn- o!-sym? [sym]
    (x!-sym? sym "o"))

  (defn- g!-sym? [sym]
    (x!-sym? sym "g"))

  (defn- o!-sym-to-g!-sym [sym]
    (symbol (str "g!" (subs (str sym) 2))))

  (defn- defmacro!-args-fix
    "Handles optional arguments for defmacro!. Given a set of arguments to
     `defmacro`, with optional docstring and attr-map, return a vector
     where nils have been inserted for missing optional arguments, and
     docstring and attr-map, if they exist, have been wrapped in
     vector (for splicing)."
    [& [name docstring attr-map args & body :as all]]
    (if-not (string? docstring)
      (apply defmacro!-args-fix name "" (drop 1 all))
      (if-not (map? attr-map)
        (apply defmacro!-args-fix name docstring {} (drop 2 all))
        [name
         (when (seq docstring) [docstring])
         (when (seq attr-map) [attr-map])
         args
         body])))

  (defmacro defmacro-g!
    "Like defmacro, but symbols starting with g! in the body will be
     let-bound to gensyms. This is the g!-part of `defmacro!`, which expands
     into it, so it has to be public."
    {:style/indent :defn}
    [& args]
    (let [[name docstring attr-map args body]
          (apply defmacro!-args-fix args)
          syms (distinct (filter g!-sym? (flatten-all body)))]
      `(defmacro ~name ~@docstring ~@attr-map ~args
         (let [~@(apply concat (for [s syms]
                                 [s `(gensym ~(subs (str s) 2))]))]
           ~@body))))

  (defmacro defmacro!
    "Like defmacro, but symbols starting with g! in the body will be
     let-bound to gensyms, and symbols starting with o! in the arguments
     vector of the defined macro will be evaluated and the corresponding
     g!-symbols will be let-bound to the results, making it easy to
     evaluate the arguments only once."
    {:style/indent :defn
     :arglists '([name docstring? attr-map? args & body])}
    [& args]
    (let [[name docstring attr-map args body]
          (apply defmacro!-args-fix args)
          os (filter o!-sym? (flatten-all args))
          gs (map o!-sym-to-g!-sym os)]
      `(defmacro-g! ~name ~@docstring ~@attr-map ~args
         `(let [~~@(interleave gs os)]
            ~~@body))))

  (defmacro! print-intermediate-results
    "Evaluates `body`, and prints the value of each call in it, and of each
     symbol that is an argument to a call and doesn't name a var. Lazy seqs
     are printed with at most 20 elements. For debugging."
    [& body]
    (letfn [(printer [real-exp original-exp]
              `(let ~[g!r real-exp]
                 (println '~original-exp " = "
                          (if (lazy-seq? ~g!r)
                            (apply list (take 20 ~g!r))
                            ~g!r))
                 ~g!r))
            (print-sym [sym]
              (if (and (symbol? sym) (not (resolve sym)))
                (printer sym sym)
                sym))
            (walk-expr [exp]
              (cond (vector? exp) (mapv walk-expr exp)
                    (map? exp) (into {} (map walk-expr exp))
                    (sequential? exp)
                    (cond (some #{'recur} (flatten exp))
                          (map walk-expr exp)
                          (= 'case (first exp))
                          exp
                          :else (let [i (map walk-expr exp)]
                                  (printer
                                   (cons (first i) (map print-sym (rest i)))
                                   exp)))
                    :else exp))]
      `(binding [*print-length* 5]
         (do ~@(map walk-expr body)))))

  (defmacro! with-indented-printlns
    "Let binds `println` to a function that is like regular `println`, but
     prints with an indent. The indent increases each time a function f is
     called and decreases when f returns, iff f was created in the code
     wrapped by a call to this macro such that it eventually (after
     macroexpansion) turns into an `fn*` form."
    {:style/indent 0}
    [& code]
    (letfn [(handle-fn* [[_ & clauses]]
              (list* 'fn* (map (fn [[args & body]]
                                 (cons args `((vswap! ~g!depth inc)
                                              (let [r# (do ~@body)]
                                                (vswap! ~g!depth dec)
                                                r#))))
                               clauses)))]
      (unqualify-syms [args]
        `(let [~g!depth (volatile! -1)
               ~'println (fn [& args]
                           (println
                            (apply str (apply str (repeat @~g!depth "  "))
                                   (interpose " " args))))]
           ~@(walk/postwalk
              (fn [form]
                (if (and (seq? form) (= 'fn* (first form)))
                  (handle-fn* (if (vector? (second form))
                                (list 'fn* (rest form))
                                form))
                  form))
              ;; Expand macros first, so we only have to deal with fn* forms.
              (walk/prewalk macroexpand code))))))

  (defmacro log-fn-io
    "Replace the function named in its var with a function that wraps it,
     and prints its input and output."
    {:style/indent 0}
    [fn-sym]
    `(alter-var-root
      #'~fn-sym
      (fn [f#]
        (fn [& args#]
          (println "Input to" '~fn-sym)
          (pp/pprint args#)
          (let [r# (apply f# args#)]
            (println "Output from" '~fn-sym)
            (pp/pprint r#)
            r#)))))

  (defmacro defmemoized
    "Like `defn` but the function will be memoized with `memoize`."
    {:style/indent :defn}
    [& args]
    (let [name (first args)]
      (if (:ns &env)
        `(do (defn ~@args)
             (set! ~name (memoize ~name)))
        `(do (defn ~@args)
             (alter-var-root (var ~name) memoize)))))

  ;; Can't use macroexpand like this in ClojureScript, that's why
  ;; it's only defined in Clojure
  (defmacro defs
    "Like `def`, but can take several symbol-value pairs, and can
     destructure like `let`."
    {:style/indent 0}
    [& bindings]
    (let [let-expr (macroexpand `(let ~(vec bindings)))
          new-let-bindings (vec (mapcat
                                 (fn [[sym expr]]
                                   (if (str/includes? (str sym) "__")
                                     [sym expr]
                                     [sym expr '_ `(def ~sym ~sym)]))
                                 (partition 2 (second let-expr))))]
      `(let* ~(vec new-let-bindings))))

  (defmacro error-printing-future
    "Like `future`, but prints stack traces to `*err*`."
    {:style/indent 0}
    [& body]
    `(future (try ~@body (catch Exception e# (.printStackTrace e# *err*))))))

#?(:clj
   (do
     (defmacro start-new-thread
       "Start a new Java thread with the given `name` and `body`."
       {:style/indent 1}
       [name & body]
       `(.start (Thread. (fn [] ~@body) ~name)))

     (defn current-thread-id
       "Returns the id of the current thread."
       []
       (.getId (Thread/currentThread)))

     (defn current-thread-name
       "Returns the name of the current thread."
       []
       (.getName (Thread/currentThread)))

     (defn throw-error
       "Throws an `Error` whose message is the concatenation of `msg`."
       [& msg]
       (throw (Error. (apply str msg))))


     (defmacro take-at-least-ms
       "Execute `body` and return its value. If it takes less than `ms` ms,
        sleep for the remaining time. If it takes more, print a warning."
       {:style/indent 1}
       [ms & body]
       `(let [ms# ~ms
              start# (current-time-nanos)
              result# (do ~@body)
              took# (quot (- (current-time-nanos) start#) 1000000)]
          (if (>= ms# took#)
            (Thread/sleep (long (- ms# took#)))
            (println "WARNING:" (current-thread-name)
                     "took longer than expected to execute" '~body))
          result#))))

(defn throw-ex
  "Throws an `Exception` (in ClojureScript an `Error`) whose message is the
   concatenation of `msg`."
  [& msg]
  (throw (#?(:clj Exception. :cljs js/Error.) (apply str msg))))

(defn throw-info
  "Throws an `ex-info` with the given `msg` and data `map`."
  [msg map]
  (throw (ex-info msg map)))

(defn leven-dist
  "Returns the Levenshtein distance between `s1` and `s2`."
  [s1 s2]
  ;; Wagner-Fischer algorithm. Basically does this:
  ;; ```
  ;; (defmemoized leven [s1 s2]
  ;;   (let [[c1 & r1] s1
  ;;         [c2 & r2] s2]
  ;;     (cond
  ;;       (not c1) (count s2)
  ;;       (not c2) (count s1)
  ;;       (= c1 c2) (leven r1 r2)
  ;;       :else (let [sub (leven r1 r2)
  ;;                   del (leven r1 s2)
  ;;                   ins (leven s1 r2)]
  ;;               (inc (min sub del ins))))))
  ;; ```
  ;; but with dynamic programming.
  (let [len1 (count s1)
        len2 (count s2)]
    (cond
      (zero? len1) len2
      (zero? len2) len1
      :else
      ;; A vector, since the rows are read with `nth`.
      (let [row (vec (range (inc len2)))]
        (last
         (reduce (fn [prev-row [i c1]]
                   (reduce (fn [curr-row [j c2]]
                             (let [cost (if (= c1 c2) 0 1)
                                   ins (inc (nth curr-row j))
                                   del (inc (nth prev-row (inc j)))
                                   sub (+ cost (nth prev-row j))]
                               (conj curr-row (min ins del sub))))
                           [(inc i)] (map-indexed vector s2)))
                 row (map-indexed vector s1)))))))

;;§ Math

(defn floor
  "Returns the floor of `x` as a long."
  [x]
  (long (Math/floor x)))

(defn ceil
  "Returns the ceil of `x` as a long."
  [x]
  (long (Math/ceil x)))

(defn sum
  "Sums the numbers in `nums`."
  [nums]
  (reduce + nums))

(defn product
  "Returns the product of the numbers in `nums`."
  [nums]
  (reduce * nums))

(defn normalize-by-sum
  "Returns a sequence where each number in `nums` has been divided by
   the sum of the elements in `nums`."
  [nums]
  (let [total (sum nums)]
    (map #(/ % total) nums)))

(defn sign
  "Returns 1 for positive numbers, -1 for negative numbers, and 0 for 0."
  [x]
  (condf x
    pos? 1
    neg? -1
    0))

(defn avg
  "Returns the average of `nums`."
  [nums]
  (/ (sum nums) (count nums)))

;; Could perhaps be more efficient in Java by using Random.nextGaussian
(defn- rand-gaussian*
  "Returns random Gaussian distributed number with mean 0 and standard
   deviation 1."
  []
  ;; These math functions exist in both Java and JS.
  ;; Could generate 2 values from u and u2, by also using (f Math/cos).
  (let [u (rand) u2 (rand)
        ;; (log 0) is undefined
        u (if (zero? u) (first (drop-while zero? (repeatedly rand))) u)]
    (* (Math/sqrt (* -2 (Math/log u)))
       (Math/sin (* 2 Math/PI u2)))))

(defn rand-gaussian
  "Returns a random number from a Gaussian distribution with the given
   standard deviation `sd` and `mean`, which default to 1 and 0
   respectively."
  ([] (rand-gaussian*))
  ([sd] (rand-gaussian sd 0))
  ([sd mean] (+ (* sd (rand-gaussian*)) mean)))

(defn rand-binomial
  "Returns a random number from the binomial distribution with parameters
   `n` and `p`, i.e. the number of random tests among `n` that were
   successful, with each test having success probability `p`."
  [n p]
  (apply + (repeatedly n #(if (chance p) 1 0))))

(defn rand-uniform
  "Returns a random number between `min` and `max`, with `min` and `max`
   defaulting to 0 and 1 respectively."
  ([] (rand))
  ([max] (rand max))
  ([min max] (+ min (rand (- max min)))))

(defn rand-uniform-int
  "Returns a random integer between `min` and `max`, both inclusive.
   If called with one argument, `min` defaults to 0."
  ([max] (rand-int (inc max)))
  ([min max] (+ min (rand-int (inc (- max min))))))

#?(:clj
   (let [r (java.util.Random.)]
     (defn rand-int-all-bits
       "Returns an int with all bits randomized."
       []
       (.nextInt r))))

(impl/make-v-and-str-fns [normalize-by-sum-str]
  normalize-by-sum)

;;§ Printing

(defalias pprint pp/pprint)

(defn pprint-str
  "Pprint to string."
  [x]
  (with-out-str
    (pprint x)))

(defn printit
  "Prints `xs` with `println` and returns the last of them."
  [& xs]
  (apply println xs) (last xs))

(defn printlnit
  "Like `printit`, but follows the output with a blank line."
  [& xs]
  (apply println xs) (println) (last xs))

(defn prit
  "Prints `xs` with `prn` and returns the last of them."
  [& xs]
  (apply prn xs) (last xs))

(defn tapit
  "Calls `tap>` on `x` and returns `x`."
  [x]
  (tap> x) x)

(defn pprintit
  "Prints all of `xs` but the last with `println` on one line, if there is
   more than one, then pprints the last of them and returns it."
  [& xs]
  (let [x (last xs)]
    (when (next xs) (apply println (butlast xs)))
    (pprint x)
    x))

(defn pprintlnit
  "Pprints `x` followed by a blank line and returns `x`."
  [x]
  (pprint x) (println) x)

(defn print-ex
  "Prints the message, data and stack trace of the exception `e` to
   `*err*`."
  [e]
  #?(:clj
     (binding [*out* *err*]
       (println (ex-message e))
       (pp/pprint (ex-data e))
       (.printStackTrace e *err*))
     :cljs
     (binding [*print-fn* *print-err-fn*]
       (println (ex-message e))
       (pp/pprint (ex-data e))
       (println (.-stack e)))))
