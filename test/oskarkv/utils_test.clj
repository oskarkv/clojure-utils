(ns oskarkv.utils-test
  (:require
   [clojure.string :as str]
   [oskarkv.utils :as u
    :refer
    [->$ ->>$ +>$ +>>$
     some->$ some->>$ some+>$ some+>>$
     cond->$ cond->>$ cond+>$ cond+>>$
     fn-> fn->> fn+> fn+>>
     if-lets when-lets if-somes when-somes]])
  (:use clojure.test))

(deftest ordinal-functions
  (is (= (u/third (range 10)) 2))
  (is (= (u/fifthv (vec (range 10))) 4)))

(deftest dissoc-in
  (is (= (u/dissoc-in {:a {:b 1}} [:a :b]) {:a {}}))
  (is (= (u/dissoc-in {:a {:b 1 :c 2} :b [1 2]} [:a :b] [:b 0])
         {:a {:c 2} :b [nil 2]}))
  (is (= (u/dissoc-in {} [:a]) {})))

;; (let [sum-even? (fn [& args]
;;                   (even? (reduce + args)))
;;       sum-pos? (fn [& args]
;;                  (pos? (reduce + args)))
;;       union (u/pred-union sum-even? sum-pos?)
;;       intersection (u/pred-intersection sum-even? sum-pos?)]
;;   (deftest pred-union-and-intersection
;;     (is (union -2 -5 -5))
;;     (is (not (union -2 -5 -4)))
;;     (is (intersection 1 2 3))
;;     (is (not (intersection 2 2 3)))))

(letfn [(two-more [n]
          [(* 2 n) (* 3 n)])]
  (deftest bfs
    (is (= (set (take 6 (u/bfs 1 two-more))) #{1 2 3 4 6 9}))
    (is (= (u/bfs 3 (constantly nil)) '(3))))

  (deftest dfs
    (is (= (take 6 (u/dfs 1 two-more)) '(1 2 4 8 16 32)))
    (is (= (u/dfs 3 (constantly nil)) '(3)))))

(deftest merge-nested
  (is (= (u/merge-nested +) nil))
  (is (= (u/merge-nested + {:a 1 :b -1}) {:a 1 :b -1}))
  (is (= (u/merge-nested + {:a {:b 1} :c 1} {:a {:b 1}} {:c 1} {:d 1})
         {:a {:b 2} :c 2 :d 1}))
  (is (= (u/merge-nested vector {:a 1 :b 2} {:a 2})
         {:a [1 2] :b 2})))

(deftest merge-nested-when
  (is (= (u/merge-nested-when pos? +) nil))
  (is (= (u/merge-nested-when pos? + {:a 1 :b -1}) {:a 1 :b -1}))
  (is (= (u/merge-nested-when pos? + {:a -1 :b 1} {:a -1 :b 1})
         {:a -1 :b 2}))
  (is (= (u/merge-nested-when pos? + {:a 3 :b 1} {:a -1 :b 1})
         {:a 3 :b 2}))
  (is (= (u/merge-nested-when pos? + {:a [1 -1 1]} {:a [2 2]})
         {:a [3 2 1]}))
  (is (= (u/merge-nested-when pos? + {:a '(1 -1 1)} {:a [2 2]})
         {:a [3 2 1]}))
  (is (= (u/merge-nested-when pos? vector {:a '(1 -1 1)} {:a [2 2]})
         {:a [[1 2] 2 1]})))

(deftest combine
  (is (= (u/combine +) {}))
  (is (= (u/combine + {:a 1 :b -1}) {:a 1 :b -1}))
  (is (= (u/combine + {:a {:b 1} :c 1} {:a {:b 1}} {:c 1} {:d 1})
         {:a {:b 2} :c 2 :d 1}))
  (is (= (u/combine vector {:a 1 :b 2} {:a 2})
         {:a [1 2] :b [2]})))

(deftest combine-when
  (is (= (u/combine-when pos? +) {}))
  (is (= (u/combine-when pos? + {:a 1 :b -1}) {:a 1 :b -1}))
  (is (= (u/combine-when pos? + {:a -1 :b 1} {:a -1 :b 1})
         {:a -1 :b 2}))
  (is (= (u/combine-when pos? + {:a 3 :b 1} {:a -1 :b 1})
         {:a 3 :b 2}))
  (is (= (u/combine-when pos? + {:a [1 -1 1]} {:a [2 2]})
         {:a [3 2 1]}))
  (is (= (u/combine-when pos? + {:a '(1 -1 1)} {:a [2 2]})
         {:a [3 2 1]}))
  (is (= (u/combine-when pos? vector {:a '(1 -1 1)} {:a [2 2]})
         {:a [[1 2] [2] [1]]})))

(deftest v-and-str-fns
  (is (= (u/butlastv '(1 2 3)) [1 2]))
  (is (= (u/butlast-str '(1 2 3)) "12"))
  (is (= (u/rangev 3) [0 1 2]))
  (is (= (u/range-str 3) "012"))
  (is (nil? (find-var 'oskarkv.utils/filterv))))

;;;; Threading
;; ----------------------------------------------------------------- helpers

(def first-cfg {:pos :first :glue :plain :structural? false})
(def last-cfg {:pos :last :glue :plain :structural? false})
(def first+cfg (assoc first-cfg :structural? true))
(def last+cfg (assoc last-cfg :structural? true))

(defn- ex
  "Expands in this namespace, so that `map` etc. and our macros resolve."
  [cfg init forms]
  (binding [*ns* (the-ns 'oskarkv.utils-test)]
    (u/expand cfg init forms)))

;; ------------------------------------------------------- exact expansions

(deftest fusion-expansion
  (testing "adjacent transducer steps become one sequence"
    (is (= '(clojure.core/let
             [$ s
              $ (do-something $)
              $ (clojure.core/sequence
                 (clojure.core/comp (map f) (map g) (filter h)) $)
              $ (do-something-else $)]
              $)
           (ex last-cfg 's '[do-something (map f) (map g) (filter h)
                             do-something-else]))))
  (testing "a lone transducer call is left alone"
    (is (= '(clojure.core/let [$ s $ (map f $)] $)
           (ex last-cfg 's '[(map f)]))))
  (testing "steps the user already wrote with $ fuse too"
    (is (= '(clojure.core/let
             [$ s
              $ (clojure.core/sequence
                 (clojure.core/comp (map f) (map g)) $)]
              $)
           (ex last-cfg 's '[(map f $) (map g $)]))))
  (testing "thread-first does not fuse: the collection isn't last"
    (is (= '(clojure.core/let [$ s $ (map $ f) $ (map $ g)] $)
           (ex first-cfg 's '[(map f) (map g)]))))
  (testing "multi-collection map and partition-all with a step don't fuse"
    (is (= '(clojure.core/let [$ s $ (map f c2 $) $ (map g $)] $)
           (ex last-cfg 's '[(map f c2 $) (map g $)])))
    (is (= '(clojure.core/let [$ s $ (partition-all 3 2 $) $ (map g $)] $)
           (ex last-cfg 's '[(partition-all 3 2) (map g)]))))
  (testing "bare symbols fuse when they are 0-arity transducers"
    (is (= '(clojure.core/let
             [$ s
              $ (clojure.core/sequence
                 (clojure.core/comp (distinct) (map f)) $)]
              $)
           (ex last-cfg 's '[distinct (map f)])))))

(deftest dollar-in-args-may-start-but-not-continue-a-run
  (is (= '(clojure.core/let
           [$ (range 10)
            $ (filter odd? $)
            $ (clojure.core/sequence
               (clojure.core/comp (map (fn* [p1] (- p1 (first $)))) (map inc))
               $)]
            $)
         (ex last-cfg
             '(range 10)
             '[(filter odd?)
               (map (fn* [p1] (- p1 (first $))) $)
               (map inc)]))))

(deftest number-expansion
  (is (= '(clojure.core/let [$ s $ (f $) $ (clojure.core/nth $ 3) $ (g $)] $)
         (ex first-cfg 's '[f 3 g])))
  (is (= '(clojure.core/let [$ s $ (f $) $ (clojure.core/nth $ 3) $ (g $)] $)
         (ex last-cfg 's '[f 3 g]))))

(deftest structural-expansion
  (testing "the example from the design discussion"
    (is (= '(clojure.core/let
             [$ s
              $ (let [x int]
                  (clojure.core/sequence
                   (clojure.core/comp (map x) (map str)) $))
              $ (if true (f $) (g $))]
              $)
           (ex last+cfg 's '[(let [x int] (map x) (map str))
                             (if true f g)]))))
  (testing "when and an else-less if pass the value through"
    (is (= '(clojure.core/let
             [$ s
              $ (if (seq $)
                  (clojure.core/sequence
                   (clojure.core/comp (map f) (filter g)) $)
                  $)
              $ (if (> (count $) 100) (take 100 $) $)]
              $)
           (ex last+cfg 's '[(when (seq $) (map f) (filter g))
                             (if (> (count $) 100) (take 100))]))))
  (testing "case threads the results and adds a default"
    (is (= '(clojure.core/let
             [$ s $ (case $ 1 (dec $) 2 (inc $) $)]
              $)
           (ex first+cfg 's '[(case $ 1 dec 2 inc)]))))
  (testing "condp threads the results and adds a default"
    (is (= '(clojure.core/let
             [$ s $ (condp < $ 10 (inc $) 3 (dec $) $)]
              $)
           (ex first+cfg 's '[(condp < $ 10 inc 3 dec)]))))
  (testing "a :>> function is left alone"
    (is (= '(clojure.core/let
             [$ s $ (condp re-find $ "b" :>> count $)]
              $)
           (ex first+cfg 's '[(condp re-find $ "b" :>> count)]))))
  (testing "when-lets becomes if-lets"
    (is (= '(clojure.core/let
             [$ s $ (oskarkv.utils/if-lets [a 1 b 2] (f $) $)]
              $)
           (ex first+cfg 's '[(when-lets [a 1 b 2] f)])))))

(deftest fn-expansion
  (is (= '(clojure.core/fn
           [$]
           (clojure.core/let [$ (inc $) $ (inc $)] $))
         (u/expand-fn first-cfg '[inc inc])))
  (is (= '(clojure.core/fn
           [$]
           (clojure.core/sequence (clojure.core/comp (map f) (filter g)) $))
         (u/expand-fn last-cfg '[(map f) (filter g)])))
  (is (= '(clojure.core/fn [$] $) (u/expand-fn first-cfg []))))

;; --------------------------------------------------------------- behaviour

(deftest plain-threading
  (is (= 3 (->$ 1 inc inc)))
  (is (= 8 (->$ 1 (+ 3) (* 2))))
  ;; (- 0 (- 3 1)) is -2
  (is (= -2 (->>$ 1 (- 3) (- 0))))
  (is (= :b (->$ {:a {:b 1}} :a keys first))))

(deftest numbers
  (is (= 2 (->$ [1 2 3] 1)))
  (is (= 4 (->>$ (range 10) (map inc) 3)))
  (is (= "c" (->$ ["a" "b" "c"] (conj "z") 2)))
  (is (thrown? IndexOutOfBoundsException (->$ [1 2 3] 5))))

(deftest dollar-placement
  (is (= 5 (->>$ 5 (- 10 $) (- 10 $))))
  (is (= 6 (->$ 3 (+ $ $))))
  (is (= [3 1 2 9] (->$ [3 1 2] (conj $ 9))))
  (is (= '(6 7) (->$ 5 (map #(+ $ %) [1 2]))))
  (testing "the previous value is evaluated once"
    (let [n (atom 0)]
      (is (= 4 (->$ (swap! n inc) (+ $ $) (* $ $))))
      (is (= 1 @n))))
  (testing "quoted $ is not a placement"
    (is (= '(a $) (->$ 'a (list '$)))))
  (testing "a nested threading macro's own $ is not ours"
    (is (= [1 11] (->$ 1 (vector (->$ 10 (+ $ 1)))))))
  (testing "but its first argument is evaluated in our scope"
    (is (= 21 (->$ 10 (+ 1 (->$ $ (* 2))))))))

(deftest fusion-behaviour
  (is (= '(3) (->>$ [1 2 3] (map inc) (filter odd?))))
  (testing "a longer chain, ending in a non-transducer step"
    (is (= [2 4]
           (->>$ (range 10) (map inc) (filter odd?) (map inc) (take 2) vec))))
  (testing "the same results as the lazy chain"
    (is (= (->> (range 100) (map inc) (filter even?) (take 7))
           (->>$ (range 100) (map inc) (filter even?) (take 7)))))
  (testing "works on infinite input"
    (is (= [1 3 5] (->>$ (range) (filter odd?) (take 3) vec))))
  (testing "$ in a run's first step is the input of that run"
    (is (= [0 2 4]
           (vec (->>$ (range 10)
                      (filter odd?)
                      (map #(- % (first $)) $)
                      (take 3))))))
  (testing "$ in a later step's args is the previous step, never the input"
    ;; (1 3 5 7 9) -> (1 3) -> (3 5) -> (2 4)
    (is (= [2 4]
           (->>$ (range 10)
                 (filter odd?)
                 (take 2)
                 (map #(+ % (count $)) $)
                 (map dec)
                 vec)))))

(def calls (atom []))

(defn xf-log [tag]
  (map (fn [x] (swap! calls conj [tag x]) x)))

;; Registration has to happen before the first use is compiled, so it can't
;; live inside the deftest below.
(u/register-transducer! #'xf-log 1 :coll-arity? false)

(deftest custom-transducers
  (testing "fused with built-ins; items interleave as documented"
    (reset! calls [])
    (is (= [1 2] (->>$ [1 2] (xf-log :a) (xf-log :b) vec)))
    (is (= [[:a 1] [:b 1] [:a 2] [:b 2]] @calls)))
  (testing "a lone call without a collection arity is wrapped in sequence"
    (is (= '(clojure.core/let
             [$ s $ (clojure.core/sequence (xf-log :a) $)]
              $)
           (ex last-cfg 's '[(xf-log :a)]))))
  (testing "a lone call with one is not"
    (is (= [2 3] (->>$ [1 2] (map inc))))))

(deftest some-family
  (is (nil? (some->$ nil inc)))
  (is (nil? (some->>$ nil (map inc) (filter odd?))))
  (is (nil? (some->$ {:a 1} :b inc)))
  (is (= '(3) (some->>$ [1 2] (map inc) (filter odd?))))
  (is (= 2 (some->$ [1 2 3] 1)))
  (testing "one guard in front of a fused run"
    (is (= '(clojure.core/let
             [$ s
              $ (if (clojure.core/nil? $)
                  nil
                  (clojure.core/sequence
                   (clojure.core/comp (map f) (map g)) $))]
              $)
           (ex (assoc last-cfg :glue :some) 's '[(map f) (map g)])))))

(deftest cond-family
  (is (= 2 (cond->$ 1 true inc false inc)))
  (is (= 1 (cond->$ 1 false inc)))
  (is (= [1 2 3] (cond->>$ [3 2 1] true sort (> (count $) 5) (take 1))))
  (testing "$ in a test is the current value"
    (is (= [1 2 3 4 5 6]
           (cond->>$ [1 2 3]
                     (< (count $) 5) (concat [4 5 6])
                     (> (count $) 5) sort))))
  (testing "tests see the value as threaded so far"
    (is (= 3 (cond->$ 1 true inc (= 2 $) inc (= 99 $) dec))))
  (testing "numbers work in the cond family"
    (is (= :b (cond->$ [:a :b] true 1))))
  (testing "no fusion"
    (is (= '(clojure.core/let
             [$ s
              $ (if t1 (map f $) $)
              $ (if t2 (map g $) $)]
              $)
           (ex (assoc last-cfg :glue :cond) 's '[t1 (map f) t2 (map g)])))))

(deftest structural-behaviour
  (testing "the let / if example"
    (is (= ["2" "3"]
           (vec (+>>$ [1 2]
                      (let [f inc] (map f) (map str))
                      (if true identity reverse))))))
  (testing "if picks one branch, and a missing else keeps the value"
    (is (= 6 (+>$ 5 (if true inc dec))))
    (is (= 4 (+>$ 5 (if false inc dec))))
    (is (= 5 (+>$ 5 (if false inc)))))
  (testing "when: several steps, or pass-through"
    (is (= 7 (+>$ 5 (when true inc inc))))
    (is (= 5 (+>$ 5 (when false inc inc))))
    (is (= 4 (+>$ 5 (when-not false dec)))))
  (testing "when-let and if-let"
    (is (= [2 3] (vec (+>>$ [1 2] (when-let [n (first $)] (map #(+ n %)))))))
    (is (= 5 (+>$ 5 (when-let [n nil] inc)))))
  (testing "tests see the incoming $"
    (is (= [1 2 3] (+>>$ [3 2 1] (when (> (count $) 2) sort)))))
  (testing "cond: the first matching branch, else the value"
    (is (= 6 (+>$ 5 (cond (> $ 3) inc (< $ 3) dec))))
    (is (= 4 (+>$ 2 (cond (> $ 3) inc (< $ 3) (+ 2)))))
    (is (= 3 (+>$ 3 (cond (> $ 3) inc (< $ 3) dec))))
    (is (= 0 (+>$ 3 (cond (> $ 3) inc :else (- 3))))))
  (testing "nested structure"
    (is (= 11 (+>$ 5 (if true (if false inc (+ 6)) dec)))))
  (testing "do is a pipeline"
    (is (= 7 (+>$ 5 (if true (do inc inc) dec)))))
  (testing "a nested body is fused"
    (is (= '(1 3)
           (+>>$ [0 1 2] (when (seq $) (map inc) (filter odd?))))))
  (testing "a body without $ gets one only in the + macros"
    (is (= 6 (+>$ 5 (let [x 1] (+ x))))))
  (testing "plain macros treat let as an ordinary form"
    (is (= 10 (->$ 5 (let [x $] (+ $ x)))))))

(deftest multi-binding-structural-behaviour
  (is (= 8 (+>$ 5 (if-lets [a 1 b 2] (+ a b) dec))))
  (is (= 4 (+>$ 5 (if-lets [a 1 b nil] (+ a b) dec))))
  (is (= 5 (+>$ 5 (if-lets [a 1 b nil] (+ a b)))))
  (is (= 8 (+>$ 5 (when-lets [a 1 b 2] (+ a) (+ b)))))
  (is (= 5 (+>$ 5 (when-lets [a false] inc))))
  (is (= 6 (+>$ 5 (if-somes [a false] inc dec))))
  (is (= 4 (+>$ 5 (if-somes [a nil] inc dec))))
  (is (= 6 (+>$ 5 (when-somes [a false b 0] inc))))
  (is (= 5 (+>$ 5 (when-somes [a false b nil] inc)))))

(deftest case-and-condp-behaviour
  (testing "case"
    (is (= 3 (+>$ 2 (case $ 1 dec 2 inc (+ 100)))))
    (is (= 103 (+>$ 3 (case $ 1 dec 2 inc (+ 100)))))
    (is (= 3 (+>$ 3 (case $ 1 dec 2 inc))))
    (is (= 2 (+>$ 3 (case $ (1 2) inc (3 4) dec)))))
  (testing "condp"
    (is (= 4 (+>$ 5 (condp < $ 10 inc 3 dec))))
    (is (= 101 (+>$ 1 (condp < $ 10 inc 3 dec (+ 100)))))
    (is (= 1 (+>$ 1 (condp < $ 10 inc 3 dec))))
    (is (= 3 (+>$ 5 (condp < $ 10 (do inc inc) 3 (do dec dec))))))
  (testing "condp with :>> hands the predicate's result to the function"
    (is (= 1 (+>$ "abc" (condp re-find $ #"b" :>> count))))
    (is (= "abc" (+>$ "abc" (condp re-find $ #"z" :>> count))))))

(deftest try-behaviour
  (testing "body is a pipeline"
    (is (= 13 (+>$ "12" (try (Long/parseLong) inc)))))
  (testing "catch starts from the incoming $"
    (is (= "bad: x"
           (+>$ "x"
                (try (Long/parseLong)
                     (catch NumberFormatException e (str "bad: " $)))))))
  (testing "an empty catch swallows the exception and keeps the value"
    (is (= "x"
           (+>$ "x"
                (try (Long/parseLong)
                     (catch NumberFormatException e))))))
  (testing "finally runs and is left alone"
    (let [log (atom nil)]
      (is (= 2 (+>$ 1 (try inc (finally (reset! log $))))))
      (is (= 1 @log)))))

(deftest combined-families
  (is (= 11 (some+>$ 5 (if true inc dec) (when true inc) (+ 4))))
  (testing "stops at nil"
    (is (nil? (some+>$ {:a 1} (if true :b) inc))))
  (is (= '(3) (cond+>>$ [1 2] true (when (seq $) (map inc) (filter odd?)))))
  (is (= 1 (cond+>$ 1 false (if true inc)))))

(deftest fn-macros
  (is (= 3 ((fn-> inc inc) 1)))
  (is (= '(3) ((fn->> (map inc) (filter odd?)) [1 2])))
  (is (= 1 ((fn->) 1)))
  (testing "the argument is $"
    (is (= 8 ((fn-> (+ $ $)) 4))))
  (testing "the + versions thread into structural forms"
    (is (= 14 ((fn+> (if (even? $) (+ 10) dec)) 4)))
    (is (= 2 ((fn+> (if (even? $) (+ 10) dec)) 3)))
    (is (= '(2 3) ((fn+>> (when (seq $) (map inc))) [1 2]))))
  (testing "the $ in a nested fn macro is its own"
    (is (= '(11 12) (->>$ [1 2] (map (fn-> (+ $ 10))))))))

(deftest multi-binding-conditionals
  (testing "if-lets"
    (is (= 3 (if-lets [a 1 b 2] (+ a b) :no)))
    (is (= :no (if-lets [a 1 b nil] (+ a b) :no)))
    (is (= :no (if-lets [a 1 b false] (+ a b) :no)))
    (is (= 2 (if-lets [a 1 b (inc a)] b :no)))
    (is (= [1 2] (if-lets [[x] [1] y 2] [x y] :no)))
    (is (= :yes (if-lets [] :yes :no)))
    (is (nil? (if-lets [a 1] nil :no)) "a nil result is not the else branch")
    (is (nil? (if-lets [a nil] :yes))))
  (testing "if-lets stops at the first failure and evaluates else once"
    (let [n (atom 0)]
      (is (= :no (if-lets [a nil b (swap! n inc)] :yes :no)))
      (is (= 0 @n))
      (is (= 1 (if-lets [a 1 b nil c 3] :yes (swap! n inc))))
      (is (= 1 @n))))
  (testing "if-somes: false passes, nil does not"
    (is (= :yes (if-somes [a false b 0] :yes :no)))
    (is (= :no (if-somes [a false b nil] :yes :no))))
  (testing "when-lets and when-somes"
    (is (= 3 (when-lets [a 1 b 2] (inc a) (+ a b))))
    (is (nil? (when-lets [a 1 b nil] :yes)))
    (is (= :yes (when-lets [] :yes)))
    (is (= :yes (when-somes [a false b 0] :yes)))
    (is (nil? (when-somes [a false b nil] :yes)))))

(deftest errors
  (is (thrown? Exception (macroexpand-1 `(u/cond->$ 1 true))))
  (is (thrown? Exception (macroexpand-1 `(u/+>$ 1 (if true)))))
  (is (thrown? Exception (macroexpand-1 `(u/+>$ 1 (cond a)))))
  (is (thrown? Exception (macroexpand-1 `(u/if-lets [a] 1 2)))))

;; ---------------------------------------------------------------- consumers

(defn sum-all [coll]
  (reduce + 0 coll))

;; As with transducers, registration has to come before the first use.
(u/register-consumer! #'sum-all 0)

(deftest consumer-expansion
  (testing "a run is handed to the consumer that follows it"
    (is (= '(clojure.core/let
             [$ s
              $ (mapv f3 (clojure.core/eduction (map f1) (map f2) $))]
              $)
           (ex last-cfg 's '[(map f1) (map f2) (mapv f3)]))))
  (testing "a single transducer is enough"
    (is (= '(clojure.core/let
             [$ s $ (vec (clojure.core/eduction (filter p) $))]
              $)
           (ex last-cfg 's '[(filter p) vec]))))
  (testing "a consumer with nothing before it is left alone"
    (is (= '(clojure.core/let [$ s $ (mapv f $)] $)
           (ex last-cfg 's '[(mapv f)]))))
  (testing "a consumer whose own arguments mention $ is not absorbed"
    (is (= '(clojure.core/let
             [$ s $ (map inc $) $ (into (empty $) $)]
              $)
           (ex last-cfg 's '[(map inc) (into (empty $) $)]))))
  (testing "a consumer ends the run, and a new one can start after it"
    (is (= '(clojure.core/let
             [$ s
              $ (mapv g (clojure.core/eduction (map f) $))
              $ (clojure.core/sequence (clojure.core/comp (map h) (map i)) $)]
              $)
           (ex last-cfg 's '[(map f) (mapv g) (map h) (map i)]))))
  (testing "a run that starts with a step that mentions $ can be absorbed"
    (is (= '(clojure.core/let
             [$ s
              $ (vec (clojure.core/eduction
                      (map (fn* [p1] (- p1 (first $)))) $))]
              $)
           (ex last-cfg 's '[(map (fn* [p1] (- p1 (first $))) $) vec]))))
  (testing "a run with halt-when is never absorbed"
    (is (= '(clojure.core/let
             [$ s
              $ (clojure.core/sequence
                 (clojure.core/comp (map f) (halt-when p)) $)
              $ (vec $)]
              $)
           (ex last-cfg 's '[(map f) (halt-when p) vec]))))
  (testing "the arity has to match"
    (is (= '(clojure.core/let [$ s $ (map f $) $ (reduce g $)] $)
           (ex last-cfg 's '[(map f) (reduce g)]))))
  (testing "count and sort are not consumers"
    (is (= '(clojure.core/let [$ s $ (map f $) $ (count $)] $)
           (ex last-cfg 's '[(map f) count])))
    (is (= '(clojure.core/let [$ s $ (map f $) $ (sort $)] $)
           (ex last-cfg 's '[(map f) sort]))))
  (testing "the some family keeps one guard in front of the whole thing"
    (is (= '(clojure.core/let
             [$ s
              $ (if (clojure.core/nil? $)
                  nil
                  (vec (clojure.core/eduction (map f) $)))]
              $)
           (ex (assoc last-cfg :glue :some) 's '[(map f) vec]))))
  (testing "nothing happens in thread-first or in the cond family"
    (is (= '(clojure.core/let [$ s $ (mapv $ f)] $)
           (ex first-cfg 's '[(mapv f)])))
    (is (= '(clojure.core/let
             [$ s $ (if t1 (map f $) $) $ (if t2 (vec $) $)]
              $)
           (ex (assoc last-cfg :glue :cond) 's '[t1 (map f) t2 vec])))))

(defmacro same-as-lazy
  "Checks that a pipeline gives the same result as the lazy `->>`, for a few
   sources, including an empty one and nil."
  [& steps]
  `(doseq [src# [(range 10) [] [7] nil]]
     (is (= (->> src# ~@steps) (->>$ src# ~@steps)) ~(pr-str steps))))

(deftest consumers-match-the-lazy-pipeline
  (same-as-lazy (map inc) (filter odd?) vec)
  (same-as-lazy (map inc) (filter odd?) set)
  (same-as-lazy (map inc) (filter odd?) (mapv str))
  (same-as-lazy (map inc) (filter odd?) (filterv #(> % 3)))
  (same-as-lazy (map inc) (filter odd?) (into []))
  (same-as-lazy (map inc) (filter odd?) (into #{}))
  (same-as-lazy (map inc) (filter odd?) (into [] (map -)))
  (same-as-lazy (map inc) (filter odd?) (into {} (map (juxt identity str))))
  (same-as-lazy (map inc) (filter odd?) (reduce + 0))
  (same-as-lazy (map inc) (filter odd?) (reduce (fn [a b] (+ a b)) 0))
  (same-as-lazy (map inc) (filter odd?) (reduce conj []))
  (same-as-lazy (map inc) (filter odd?) (transduce (map -) +))
  (same-as-lazy (map inc) (filter odd?) (transduce (map -) + 100))
  (same-as-lazy (map #(mod % 3)) (filter odd?) frequencies)
  (same-as-lazy (map inc) (group-by even?))
  (testing "a run that produces nothing"
    (same-as-lazy (map inc) (filter neg?) vec)
    (same-as-lazy (map inc) (filter neg?) (reduce + 0)))
  (testing "stateful and early-terminating transducers"
    (same-as-lazy (partition-all 3) (mapv vec))
    (same-as-lazy (map #(quot % 2)) dedupe (mapv str))
    (same-as-lazy (take 3) vec)
    (same-as-lazy (drop-while #(< % 4)) (take-nth 2) set)))

(deftest consumers-on-infinite-input
  (is (= [1 3 5] (->>$ (range) (filter odd?) (take 3) vec)))
  (is (= 9 (->>$ (range) (filter odd?) (take 3) (reduce + 0)))))

(deftest run!-consumer
  (let [seen (atom [])]
    (is (nil? (->>$ (range 6)
                    (map inc)
                    (filter odd?)
                    (run! #(swap! seen conj %)))))
    (is (= [1 3 5] @seen))))

(defmacro runs-once
  "Checks that a consumer reads its source once: the transducer in front of it
   sees every item once, not twice."
  [& consumer]
  `(let [n# (atom 0)]
     (->>$ (range 10) (map (fn [x#] (swap! n# inc) x#)) ~@consumer)
     (is (= 10 @n#) ~(pr-str consumer))))

(deftest consumers-read-the-source-once
  (runs-once vec)
  (runs-once set)
  (runs-once (mapv identity))
  (runs-once (filterv pos?))
  (runs-once (into []))
  (runs-once (reduce + 0))
  (runs-once frequencies)
  (runs-once (group-by odd?))
  (runs-once (run! identity))
  (runs-once (transduce (map inc) + 0)))

(deftest halt-when-is-never-handed-to-a-consumer
  (is (= [1 2 3] (->>$ (range 7) (halt-when #{3}) (mapv inc))))
  (is (= {0 1 1 1 2 1} (->>$ (range 7) (halt-when #{3}) frequencies))))

(deftest non-consumers-still-work
  (is (= 5 (->>$ (range 10) (filter odd?) count)))
  (is (= '(2 3 4) (->>$ [3 1 2] (map inc) sort)))
  (is (= 6 (->>$ [1 5 3] (map inc) (reduce max)))))

(deftest custom-consumers
  (is (= 15 (->>$ (range 5) (map inc) sum-all)))
  (is (= '(clojure.core/let
           [$ s $ (sum-all (clojure.core/eduction (map f) $))]
            $)
         (ex last-cfg 's '[(map f) sum-all]))))

(deftest registration-docstrings
  (doseq [v [#'u/register-transducer! #'u/register-consumer!]]
    (is (every? #(<= (count %) 80) (str/split-lines (:doc (meta v))))
        (str v))))
