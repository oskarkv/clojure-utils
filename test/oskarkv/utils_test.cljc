(ns oskarkv.utils-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [oskarkv.utils :as u
    :refer
    [->$ ->>$ +>$ +>>$
     some->$ some->>$ some+>$ some+>>$
     cond->$ cond->>$ cond+>$ cond+>>$
     fn->$ fn->>$ fn+>$ fn+>>$
     if-lets when-lets if-somes when-somes]])
  ;; The test macros below are defined in Clojure, so ClojureScript has to
  ;; load them from the Clojure side of this file.
  #?(:cljs (:require-macros [oskarkv.utils-test :refer [same-as-lazy
                                                        runs-once]])))

(deftest ordinal-functions
  (is (= (u/third (range 10)) 2))
  (is (= (u/fifthv (vec (range 10))) 4)))

(deftest dissoc-in
  (is (= (u/dissoc-in {:a {:b 1}} [:a :b]) {:a {}}))
  (is (= (u/dissoc-in {:a {:b 1 :c 2} :b [1 2]} [:a :b] [:b 0])
         {:a {:c 2} :b [nil 2]}))
  (is (= (u/dissoc-in {} [:a]) {})))

(deftest multiarg-predicate-combinators
  (let [sum-even? (fn [& args]
                    (even? (reduce + args)))
        sum-pos? (fn [& args]
                   (pos? (reduce + args)))
        union (u/some-multiarg-fn sum-even? sum-pos?)
        intersection (u/every-multiarg-pred sum-even? sum-pos?)]
    (testing "union: some predicate holds for the args"
      (is (union -2 -5 -5))
      (is (not (union -2 -5 -4))))
    (testing "intersection: every predicate holds for the args"
      (is (intersection 1 2 3))
      (is (not (intersection 2 2 3)))))
  (testing "some-multiarg-fn returns the first logical true value, and stops"
    (let [n (atom 0)
          f (u/some-multiarg-fn (constantly nil)
                                (constantly :first)
                                (fn [& _] (swap! n inc)))]
      (is (= :first (f 1 2)))
      (is (zero? @n))))
  (testing "every-multiarg-pred stops at the first predicate that fails"
    (let [n (atom 0)
          p (u/every-multiarg-pred (constantly false)
                                   (fn [& _] (swap! n inc) true))]
      (is (false? (p 1 2)))
      (is (zero? @n)))))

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
  #?(:clj
     (is (nil? (find-var 'oskarkv.utils/filterv)))))

(deftest keepcat
  (testing "nils inside the collections f returns are discarded"
    (is (= [1 3 2 4] (u/keepcat identity [[1 nil 3] [2 4 nil]]))))
  (testing "a nil result from f is fine, and false is kept"
    (is (= [1 false] (u/keepcat identity [[1] nil [false nil]]))))
  (testing "more than one coll, as with map"
    (is (= [1 3 2 4] (u/keepcat (fn [a b] [a nil b]) [1 2] [3 4]))))
  (testing "transducer"
    (is (= [1 1 2 2] (into [] (u/keepcat (fn [x] [x nil x])) [1 2]))))
  (testing "lazy"
    (is (= [0 1] (take 2 (u/keepcat (fn [x] [nil x]) (range)))))))

(defn- seq-nodes
  "The seqs anywhere inside `x`, including `x` itself."
  [x]
  (filter seq? (tree-seq coll? seq x)))

(deftest vectorize
  (testing "seqs at any depth become vectors"
    (let [result (u/vectorize '(1 (2 (3 4)) 5))]
      (is (= [1 [2 [3 4]] 5] result))
      (is (vector? result))
      ;; = can't tell a list from a vector, so look for seqs directly.
      (is (empty? (seq-nodes result)))))
  (testing "other collections are kept, and the seqs in them are vectorized"
    (let [result (u/vectorize {:a '(1 (2)) :b [(map inc [1 2])] :c #{'(3)}})]
      (is (= {:a [1 [2]] :b [[2 3]] :c #{[3]}} result))
      (is (map? result))
      (is (vector? (:b result)))
      (is (set? (:c result)))
      (is (empty? (seq-nodes result)))))
  (testing "anything that is not a collection is returned as it is"
    (is (= 5 (u/vectorize 5)))
    (is (nil? (u/vectorize nil)))))

(deftest vectorize-all
  (testing "collections at any depth become vectors"
    (let [result (u/vectorize-all '(1 #{2} (3 [4])))]
      (is (= [1 [2] [3 [4]]] result))
      (is (every? vector? (filter coll? (tree-seq coll? seq result))))))
  (testing "a map becomes a vector of entry vectors"
    (let [result (u/vectorize-all {:a '(1 2) :b #{3}})]
      (is (= [[:a [1 2]] [:b [3]]] result))
      (is (every? vector? (filter coll? (tree-seq coll? seq result))))))
  (testing "anything that is not a collection is returned as it is"
    (is (= :a (u/vectorize-all :a)))
    (is (nil? (u/vectorize-all nil)))))

;;;; General

(defn- mean-and-sd [xs]
  (let [n (count xs)
        mean (/ (reduce + xs) n)
        variance (/ (reduce + (map #(let [d (- % mean)] (* d d)) xs)) n)]
    [mean (Math/sqrt variance)]))

(deftest rand-gaussian
  ;; The bounds are many standard errors wide, so this practically never fails
  ;; by chance.
  (testing "no arguments: mean 0, sd 1"
    (let [[mean sd] (mean-and-sd (repeatedly 20000 u/rand-gaussian))]
      (is (< -0.1 mean 0.1))
      (is (< 0.9 sd 1.1))))
  (testing "sd only: mean 0"
    (let [[mean sd] (mean-and-sd (repeatedly 20000 #(u/rand-gaussian 2)))]
      (is (< -0.2 mean 0.2))
      (is (< 1.8 sd 2.2))))
  (testing "sd and mean"
    (let [[mean sd] (mean-and-sd (repeatedly 20000 #(u/rand-gaussian 2 10)))]
      (is (< 9.8 mean 10.2))
      (is (< 1.8 sd 2.2)))))

(deftest reject-indices
  (is (= [2 3] (u/reject-indices [1 2 3] [0])))
  (is (= [nil 3] (u/reject-indices [1 nil 3] [0])) "nil elements are kept")
  (is (= [false 3] (u/reject-indices [false 2 3] [1])))
  (is (= [1 2 3] (u/reject-indices [1 2 3] [])))
  (is (vector? (u/reject-indices '(1 2 3) [1]))))

(deftest reject-keys
  (is (= {:b 2} (u/reject-keys {:a 1 :b 2} [:a])))
  (is (= {:a 2} (u/reject-keys {nil 1 :a 2} [nil])) "nil can be a key")
  (is (= {:a 2} (u/reject-keys {false 1 :a 2} [false])))
  (is (= {:a 1} (u/reject-keys {:a 1} [])))
  (is (= {:a 1} (u/reject-keys {:a 1} [:x])))
  (testing "the type and the metadata of the map are kept"
    (let [r (u/reject-keys (with-meta (sorted-map :b 2 :a 1 :c 3) {:tag 1})
                           [:b])]
      (is (= {:a 1 :c 3} r))
      (is (sorted? r))
      (is (= {:tag 1} (meta r))))))

(deftest keys-of-val
  (is (= #{:a :c} (u/keys-of-val {:a 1 :b 2 :c 1} 1)))
  (is (= #{:a} (u/keys-of-val {:a nil :b 1} nil)))
  (is (= #{} (u/keys-of-val {:a 1} 2)))
  (is (= #{} (u/keys-of-val {} 1))))

(deftest filter-and-remove-vals
  (is (= {:a 1 :c 3} (u/filter-vals odd? {:a 1 :b 2 :c 3})))
  (is (= {:b 2} (u/remove-vals odd? {:a 1 :b 2 :c 3})))
  (is (= {:a 1} (u/remove-map-nils {:a 1 :b nil})))
  (is (= {} (u/filter-vals odd? nil)))
  (is (= {} (u/remove-vals odd? nil)))
  (testing "the type and the metadata of the map are kept"
    (let [m (with-meta (sorted-map :c 3 :a 1 :b 2) {:tag 1})]
      (doseq [r [(u/filter-vals odd? m) (u/remove-vals even? m)]]
        (is (= {:a 1 :c 3} r))
        (is (sorted? r))
        (is (= {:tag 1} (meta r)))))))

(deftest dissoc-in-edge-cases
  (testing "a path that does not lead anywhere leaves the structure alone"
    (is (= {:a nil :b 1} (u/dissoc-in {:a nil :b 1} [:a :x])))
    (is (= {:a false} (u/dissoc-in {:a false} [:a :x])))
    (is (= {:a 5} (u/dissoc-in {:a 5} [:a :x])))
    (is (= {:a {:b 1}} (u/dissoc-in {:a {:b 1}} [:c :d])))
    (is (= {:a {:b 1}} (u/dissoc-in {:a {:b 1}} [:a :c])))
    (is (= [1 2] (u/dissoc-in [1 2] [5])))
    (is (nil? (u/dissoc-in nil [:a]))))
  (testing "a vector gets nil, a map loses the key"
    (is (= [1 nil 3] (u/dissoc-in [1 2 3] [1])))
    (is (= {:a [nil 2]} (u/dissoc-in {:a [1 2]} [:a 0])))
    (is (= {:a [{}]} (u/dissoc-in {:a [{:b 1}]} [:a 0 :b])))))

(deftest assoc-ins
  (is (= {:a 1} (u/assoc-ins {} [:a] 1)))
  (is (= {:a {:b 1} :c 2} (u/assoc-ins {} [:a :b] 1 [:c] 2)))
  (is (= {:a 1 :b 2 :c 3} (u/assoc-ins {} [:a] 1 [:b] 2 [:c] 3)))
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
               (u/assoc-ins {} [:a] 1 [:b])))
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
               (u/assoc-ins {} [:a] 1 [:b] 2 [:c]))))

(deftest move-and-swap
  (is (= {:b 1} (u/move {:a 1} :a :b)))
  (is (= {:a 1} (u/move {:a 1} :a :a)) "moving onto itself changes nothing")
  (is (= {:a 2 :b 1} (u/swap {:a 1 :b 2} :a :b)))
  (is (= {:a {:c 1}} (u/move-in {:a {:b 1}} [:a :b] [:a :c])))
  (is (= {:a {:b 1}} (u/move-in {:a {:b 1}} [:a :b] [:a :b])))
  (is (= {:a {:b 2} :c {:d 1}}
         (u/swap-in {:a {:b 1} :c {:d 2}} [:a :b] [:c :d]))))

(deftest rec==
  (is (u/rec== 1))
  (is (u/rec== 1 1.0))
  (is (u/rec== [1 [2 3]] '(1.0 (2 3.0))))
  (is (u/rec== {:a 1 :b [2]} {:b [2.0] :a 1.0})
      "maps are compared by key, not by order")
  (is (u/rec== 1 1.0 1))
  (is (not (u/rec== {:a 1} {:a 1 :b 2})))
  (is (not (u/rec== {:a 1} {:b 1})))
  (is (not (u/rec== [[1 2]] {1 2})) "a map is not a vector of entries")
  (is (not (u/rec== [1 2] [1 2 3])))
  (is (not (u/rec== 1 1 2)))
  (is (not (u/rec== 2 1 1)))
  (is (not (u/rec== :a "a")))
  (is (u/rec== #{1} #{1})))

(deftest condf
  (is (= :neg (u/condf -1 pos? :pos neg? :neg :zero)))
  (is (= :zero (u/condf 0 pos? :pos neg? :neg :zero)))
  (is (nil? (u/condf 0 pos? :pos neg? :neg)))
  (is (= :default (u/condf 0 :default)))
  (is (nil? (u/condf 0)))
  (testing "obj is evaluated once"
    (let [n (atom 0)]
      (is (= :pos (u/condf (swap! n inc) neg? :neg zero? :zero pos? :pos)))
      (is (= 1 @n)))))

(deftest iterate-some
  (let [f {0 1, 1 false, false 2, 2 3}]
    (is (= [0 1 false 2 3] (vec (u/iterate-some f 0)))
        "false is a value like any other"))
  (is (= [0 1 2 3] (vec (u/iterate-some {0 1 1 2 2 3} 0))))
  (is (empty? (u/iterate-some identity nil)))
  (is (= [5] (vec (u/iterate-some (constantly nil) 5))))
  (is (= [0 1 2] (take 3 (u/iterate-some inc 0))) "lazy"))

(deftest takes
  (is (= [[1 2] [3] [4 5 6]] (map vec (u/takes [2 1 3] (range 1 10)))))
  (is (= [[1 2 3]] (map vec (u/takes [3] [1 2 3 4]))))
  (is (empty? (u/takes [] [1 2])))
  (testing "lazy: the numbers can be an infinite seq"
    (is (= [[0 1] [2 3]] (map vec (take 2 (u/takes (repeat 2) (range))))))))

(deftest transpose
  (is (= [[1 3] [2 4]] (u/transpose [[1 2] [3 4]])))
  (is (= [[1 4] [2 5] [3 6]] (u/transpose [[1 2 3] [4 5 6]])))
  (is (= [[1] [2]] (u/transpose [[1 2]])))
  (is (= [] (u/transpose [])))
  (is (= [] (u/transpose nil))))

(deftest uneven-interleave
  (is (= [1 2 :a 3 4 :b 5] (u/uneven-interleave [1 2 3 4 5] [:a :b])))
  (is (= [1 2 :a 3 4 :b 5] (u/uneven-interleave [:a :b] [1 2 3 4 5])))
  (is (= [1 2 3] (u/uneven-interleave [1 2 3] [])))
  (is (empty? (u/uneven-interleave [] []))))

(deftest nextv
  (is (= [2 3] (u/nextv [1 2 3])))
  (is (vector? (u/nextv '(1 2 3))))
  (is (nil? (u/nextv [1])))
  (is (nil? (u/nextv [])))
  (is (nil? (u/nextv nil))))

(deftest flip-and-flips
  (is (= [2 1] ((u/flip vector) 1 2)))
  (is (= [2 1 3 4] ((u/flip vector) 1 2 3 4)))
  (is (= [3 2 1] ((u/flips vector) 1 2 3))))

(deftest indices-of
  (is (= [1 3] (u/indices-of even? [1 2 3 4])))
  (is (= [0 2] (u/indices-of-x :a [:a :b :a])))
  (is (= [1] (u/indices-of-x nil [1 nil 2])))
  (is (= 2 (u/first-index-of #(> % 2) [1 2 3 4])))
  (is (= 1 (u/first-index-of-x :b [:a :b]))))

(deftest fmap
  (is (= {:a 2 :b 3} (u/fmap inc {:a 1 :b 2})))
  (is (= {:a [1 3] :b [2 4]} (u/fmap vector {:a 1 :b 2} [3 4])))
  (is (= {:m 1} (meta (u/fmap inc (with-meta {:a 1} {:m 1})))))
  (is (vector? (u/fmap inc [1 2])) "with one collection, vectors stay vectors"))

(deftest random-selection
  (testing "random-element"
    (is (contains? #{1 2 3} (u/random-element [1 2 3])))
    (is (contains? #{1 2 3} (u/random-element '(1 2 3))))
    (is (contains? #{1 2 3} (u/random-element #{1 2 3})))
    (is (= [:a 1] (vec (u/random-element {:a 1}))))
    (is (= #{1 2 3} (set (repeatedly 300 #(u/random-element [1 2 3])))))
    (is (nil? (u/random-element [])))
    (is (nil? (u/random-element nil)))
    (is (nil? (u/random-element {}))))
  (testing "random-elements"
    (is (= 2 (count (u/random-elements 0.5 [1 2 3 4]))))
    (is (= #{1 2 3 4} (set (u/random-elements 1 [1 2 3 4]))))
    (is (= 2 (count (u/random-elements 0.5 {:a 1 :b 2 :c 3 :d 4}))) "maps work")
    (is (empty? (u/random-elements 0.5 []))))
  (testing "select-random-keys"
    (let [m {:a 1 :b 2 :c 3}
          r (u/select-random-keys m 2)]
      (is (= 2 (count r)))
      (is (every? (fn [[k v]] (= (m k) v)) r)))
    (is (= {:a 1} (u/select-random-keys {:a 1} 5)))
    (is (= {} (u/select-random-keys {} 2))
        "an empty map has no keys to shuffle")))

(deftest infinite-shuffle
  (is (nil? (u/infinite-shuffle [])))
  (is (nil? (u/infinite-shuffle nil)))
  (is (= [0 1 2] (sort (take 3 (u/infinite-shuffle [0 1 2])))))
  (is (every? #(= [0 1 2] (sort %))
              (partition 3 (take 30 (u/infinite-shuffle [0 1 2]))))
      "every block of three is a permutation"))

(deftest all-pairs
  (is (= #{[1 2] [1 3] [2 3]} (u/all-pairs [1 2 3])))
  (is (= #{#{1 2} #{1 3} #{2 3}} (u/all-set-pairs [1 2 3])))
  (is (= #{} (u/all-pairs [1])))
  (is (= #{} (u/all-pairs [])))
  (is (= #{} (u/all-pairs nil))))

(deftest normalize-by-sum
  (is (= [0.25 0.75] (u/normalize-by-sum [1.0 3.0])))
  (is (= [0.5 0.5] (u/normalize-by-sum [2.0 2.0])))
  (is (< (Math/abs (- 1.0 (reduce + (u/normalize-by-sum [1 2 3 4])))) 1e-9))
  (is (empty? (u/normalize-by-sum [])))
  (is (vector? (u/normalize-by-sumv [1.0 3.0]))))

(deftest search-with-cycles
  (let [graph {1 [2 3] 2 [4] 3 [4] 4 [1 5] 5 []}
        succ #(get graph % [])]
    (is (= [1 2 4 5 3] (u/dfs 1 succ)))
    (is (= [#{1} #{2 3} #{4} #{5}] (u/bfs-waves 1 succ)))
    (is (= 5 (count (u/bfs 1 succ))))
    (is (= #{1 2 3 4 5} (set (u/bfs 1 succ)))))
  (testing "nil and false are nodes like any other"
    (let [graph {1 [nil false] nil [1] false [nil]}
          succ #(get graph % [])]
      (is (= [1 nil false] (u/dfs 1 succ)))
      (is (= 3 (count (u/bfs 1 succ))))
      (is (= #{1 nil false} (set (u/bfs 1 succ))))))
  (testing "dfs does not use the stack for depth"
    (is (= 50000 (count (u/dfs 0 #(when (< % 49999) [(inc %)]))))))
  (testing "dfs is lazy"
    (is (= [0 1 2] (take 3 (u/dfs 0 (fn [n] [(inc n)])))))))

(deftest merge-nested-when-reduces-all-at-once
  (testing "all the elements that satisfy pred are reduced together"
    (is (= 9 (u/merge-nested-when odd? + 1 3 5)))
    (is (= {:a 9} (u/merge-nested-when odd? + {:a 1} {:a 3} {:a 5})))
    (is (= {:a {:b 9}} (u/merge-nested-when odd? + {:a {:b 1}} {:a {:b 3}}
                                            {:a {:b 5}}))))
  (testing "the others are discarded"
    (is (= 4 (u/merge-nested-when odd? + 1 2 3)))
    (is (= {:a 4} (u/merge-nested-when odd? + {:a 1} {:a 2} {:a 3}))))
  (testing "f is applied in order"
    (is (= -4 (u/merge-nested-when pos? - 1 2 -7 3))))
  (testing "if nothing satisfies pred, the last one wins"
    (is (= 6 (u/merge-nested-when odd? + 2 4 6))))
  (testing "the type of the first map is kept"
    (let [r (u/merge-nested-when pos? + (sorted-map :b 1) {:a 2})]
      (is (= {:a 2 :b 1} r))
      (is (sorted? r)))))

(deftest walk-with-state
  (let [collect (fn [s x] [(if (coll? x) s (conj s x)) x])
        leaves (fn [walk tree] (first (walk collect [] tree)))]
    (doseq [[name walk] [["prewalk" u/prewalk-with-state]
                         ["postwalk" u/postwalk-with-state]]]
      (testing (str name " visits the leaves from left to right")
        (is (= [1 2 3] (leaves walk '(1 2 3))))
        (is (= [1 2 3] (leaves walk [1 2 3])))
        (is (= [1 2 3 4] (leaves walk '(1 (2 3) 4))))
        (is (= [:a 1 2 :b 3 4]
               (leaves walk (array-map :a [1 2] :b '(3 4))))))
      (testing (str name " returns the tree")
        (let [tree '(1 (2 [3]) {:a 4})
              [_ result] (walk (fn [s x] [s x]) nil tree)]
          (is (= tree result))
          (is (seq? result))
          (is (seq? (second result))))))
    (testing "prewalk walks into what f returns"
      (let [[state result] (u/prewalk-with-state
                            (fn [s x]
                              (if (= x :a)
                                [s [1 2]]
                                [(if (coll? x) s (conj s x)) x]))
                            []
                            [:a])]
        (is (= [1 2] state))
        (is (= [[1 2]] result))))))

(deftest empty-star
  (is (= [] (u/empty* (first {1 2}))) "a map entry is emptied to a vector")
  (is (= {} (u/empty* {1 2})))
  (is (= '() (u/empty* '(1 2)))))

#?(:clj
   (deftest array-predicate
     (is (u/array? (int-array 3)))
     (is (u/array? (object-array 0)))
     (is (u/array? (make-array String 2)))
     (is (not (u/array? [1 2])))
     (is (not (u/array? "abc")))
     (is (false? (u/array? nil)))))

(deftest transduce-star
  (testing "with one collection it is transduce"
    (is (= 9 (u/transduce* (map inc) + [1 2 3])))
    (is (= 109 (u/transduce* (map inc) + 100 [1 2 3]))))
  (let [rf (fn
             ([] [])
             ([acc] (conj acc :done))
             ([acc x] (conj acc x)))]
    (testing "the completion arity is called"
      (is (= [2 3 :done] (u/transduce* (map identity) rf [] [2 3])))
      (is (= [[1 :a] [2 :b] :done]
             (u/transduce* (map vector) rf [] [1 2] [:a :b]))))
    (testing "an early termination by the transducer"
      (is (= [[1 :a] [2 :b] :done]
             (u/transduce* (comp (map vector) (take 2))
                           rf [] [1 2 3] [:a :b :c]))))
    (testing "an early termination by the reducing function"
      (is (= [[1 :a] [2 :b] :stop :done]
             (u/transduce*
              (map vector)
              (fn
                ([acc] (conj acc :done))
                ([acc x] (if (= 2 (count acc))
                           (reduced (conj acc :stop))
                           (conj acc x))))
              []
              [1 2 3] [:a :b :c]))))
    (testing "several collections"
      (is (= 21 (u/transduce* (map +) + 0 [1 2 3] [4 5 6])))
      (is (= 12 (u/transduce* (map +) + 0 [1 2] [3 4] [1 1]))))))

(deftest into-star
  (is (= [] (u/into*)))
  (is (= [1] (u/into* [1])))
  (is (= [1 2 3] (u/into* [1] [2 3])))
  (is (= [2 3 4] (u/into* [] (map inc) [1 2 3])))
  (is (= [[1 :a] [2 :b]] (u/into* [] (map vector) [1 2] [:a :b])))
  (is (= #{[1 :a]} (u/into* #{} (map vector) [1] [:a])))
  (testing "a collection that cannot be made transient"
    (is (= '([2 :b] [1 :a]) (u/into* '() (map vector) [1 2] [:a :b]))))
  (testing "the metadata of the collection is kept"
    (is (= {:m 1} (meta (u/into* (with-meta [] {:m 1}) (map vector) [1] [:a]))))
    (is (= {:m 1}
           (meta (u/into* (with-meta '() {:m 1}) (map vector) [1] [:a]))))
    (is (= {:m 1} (meta (u/into* (with-meta [] {:m 1}) [1]))))
    (is (= {:m 1} (meta (u/into* (with-meta [] {:m 1}) (map inc) [1]))))))

(defrecord TestRecord [a b])

(deftest filter-vals-on-a-record
  (is (= {:a 1} (u/filter-vals odd? (->TestRecord 1 2))))
  (is (= {:b 2} (u/remove-vals odd? (->TestRecord 1 2)))))

(deftest splitr
  (testing "without a limit it is clojure.string/split"
    (is (= ["a" "b" "c"] (u/splitr "a,b,c" #",")))
    (is (= ["a" "b"] (u/splitr "a,b,," #","))))
  (testing "a limit that is not positive is also clojure.string/split"
    (is (= ["a" "b"] (u/splitr "a,b,," #"," 0)))
    (is (= ["a" "b" "" ""] (u/splitr "a,b,," #"," -1))))
  (testing "with a positive limit it is the rightmost separators that split"
    (is (= ["a,b,c" "d"] (u/splitr "a,b,c,d" #"," 2)))
    (is (= ["a,b" "c" "d"] (u/splitr "a,b,c,d" #"," 3)))
    (is (= ["a,b,c,d"] (u/splitr "a,b,c,d" #"," 1)))
    (is (= ["a" "b" "c" "d"] (u/splitr "a,b,c,d" #"," 4)))
    (is (= ["a" "b" "c" "d"] (u/splitr "a,b,c,d" #"," 10))
        "fewer parts than the limit"))
  (testing "the separators that are left in place are the original ones"
    (is (= ["a1b2c" "d"] (u/splitr "a1b2c3d" #"\d" 2)))
    (is (= ["a1b2c" "d"] (u/splitr "a1b2c3d" #"(\d)" 2))
        "also with a capture group"))
  (testing "empty parts"
    (is (= ["a,b" ""] (u/splitr "a,b," #"," 2)) "a trailing separator")
    (is (= ["," "b"] (u/splitr ",,b" #"," 2)))
    (is (= ["a,b,"] (u/splitr "a,b," #"," 1)))
    (is (= [""] (u/splitr "" #"," 2))))
  (testing "a regex that matches zero-width can't be lined up with the parts"
    (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                 (u/splitr "abc" #"" 2)))))

#?(:clj
   (deftest take-at-least-ms
     (testing "ms is evaluated once"
       (let [n (atom 0)]
         (u/take-at-least-ms (do (swap! n inc) 5) nil)
         (is (= 1 @n))))
     (testing (str "it sleeps for the remaining time, and returns the value"
                   " of the body")
       (let [start (System/nanoTime)
             result (u/take-at-least-ms 50 :done)
             elapsed-ms (/ (- (System/nanoTime) start) 1e6)]
         (is (= :done result))
         (is (>= elapsed-ms 45))))
     (testing "it prints a warning when the body takes too long"
       (let [result (atom nil)
             out (with-out-str
                   (reset! result
                           (u/take-at-least-ms 1 (Thread/sleep 20) :slow)))]
         (is (= :slow @result))
         (is (str/includes? out "WARNING:"))))))

#?(:clj
   (deftest threads
     (is (= (.getId (Thread/currentThread)) (u/current-thread-id)))
     (is (= (.getName (Thread/currentThread)) (u/current-thread-name)))
     (let [result (promise)]
       (u/start-new-thread "test-worker"
         (deliver result [(u/current-thread-name) (u/current-thread-id)]))
       (let [[thread-name thread-id] (deref result 5000 [nil nil])]
         (is (= "test-worker" thread-name))
         (is (not= (u/current-thread-id) thread-id))))))

(deftest printing
  (let [run (fn [f & args]
              (let [r (atom nil)
                    out (with-out-str (reset! r (apply f args)))]
                [@r out]))]
    (is (= [2 "1 2\n"] (run u/printit 1 2)))
    (is (= [2 "1 2\n\n"] (run u/printlnit 1 2)))
    (is (= ["a" "1 \"a\"\n"] (run u/prit 1 "a")))
    (let [[r out] (run u/pprintit :a 1)]
      (is (= 1 r))
      (is (= [":a" "1"] (str/split-lines (str/trim out)))))
    (let [[r out] (run u/pprintit 1)]
      (is (= 1 r))
      (is (= "1" (str/trim out))))
    (let [[r out] (run u/pprintlnit 1)]
      (is (= 1 r))
      (is (= "1" (str/trim out))))))

#?(:clj
   (deftest rand-int-all-bits
     (is (integer? (u/rand-int-all-bits)))
     (is (> (count (set (repeatedly 20 u/rand-int-all-bits))) 1))))

;;; Macros

#?(:clj
   (u/defalias test-alias-of-inc inc))
#?(:clj
   (u/defalias test-alias-of-and and))

#?(:clj
   (deftest defalias
     (let [m (meta #'test-alias-of-inc)]
       (is (= 'test-alias-of-inc (:name m)))
       (is (= (the-ns 'oskarkv.utils-test) (:ns m)))
       (is (= (:doc (meta #'inc)) (:doc m)))
       (is (= (:arglists (meta #'inc)) (:arglists m))))
     (is (= 2 (test-alias-of-inc 1)))
     (testing "an alias of a macro is a macro"
       (is (:macro (meta #'test-alias-of-and)))
       (is (= 3 (test-alias-of-and 1 3))))
     (testing "aliases made by utils"
       (is (= 'invert-map (:name (meta #'u/invert-map))))
       (is (= (the-ns 'oskarkv.utils) (:ns (meta #'u/invert-map))))
       (is (= 'pprint (:name (meta #'u/pprint)))))))

(deftest with-gensyms
  (is (= [true true false]
         (u/with-gensyms [a b]
           [(symbol? a) (symbol? b) (= a b)]))))

(deftest make-map
  (let [a 1 b 2]
    (is (= {:a 1 :b 2} (u/make-map a b)))
    (is (= {} (u/make-map)))))

(deftest cond-star
  (is (= :b (u/cond* false :a true :b)))
  (is (= :b (u/cond* [false :a] [true :b])))
  (is (= 3 (u/cond* [false :a] [true 1 2 3])))
  (is (= :c (u/cond* [false :a] false :b :else :c)))
  (is (nil? (u/cond*))))

(deftest dotimes-star
  (let [seen (atom [])]
    (u/dotimes* [i 2 j 3] (swap! seen conj [i j]))
    (is (= [[0 0] [0 1] [0 2] [1 0] [1 1] [1 2]] @seen))
    (reset! seen [])
    (u/dotimes* [i 2] (swap! seen conj i))
    (is (= [0 1] @seen))))

(deftest unqualify-syms
  (is (= '(inc 1) (u/unqualify-syms [inc] '(user/inc 1))))
  (is (= '(foo foo bar/baz) (u/unqualify-syms [foo] '(a/foo b/foo bar/baz)))
      "symbols are matched by name, whatever their namespaces")
  (is (= '(foo) (u/unqualify-syms [x/foo] '(a/foo)))))

(deftest condp-star
  (is (= :b (u/condp* < 5 1 :a 10 :b)))
  (is (= :none (u/condp* < 20 1 :a 10 :b :none))))

(deftest while-let
  (let [q (atom [1 2 3])
        seen (atom [])]
    (u/while-let [x (first @q)]
      (swap! seen conj x)
      (swap! q subvec 1))
    (is (= [1 2 3] @seen)))
  (testing "destructuring"
    (let [pairs (atom [[1 2] [3 4]])
          sums (atom [])]
      (u/while-let [[a b] (first @pairs)]
        (swap! sums conj (+ a b))
        (swap! pairs subvec 1))
      (is (= [3 7] @sums))))
  (testing "expr does not see the bindings of the previous iteration"
    (let [cell (atom 3)
          x cell
          seen (atom [])]
      (u/while-let [x (when (pos? @x) @x)]
        (swap! seen conj x)
        (swap! cell dec))
      (is (= [3 2 1] @seen)))))

#?(:clj
   (u/deftype- TestPrivateType [a]))

#?(:clj
   (deftest deftype-
     (is (:private (meta #'->TestPrivateType)))
     (is (= 1 (.a (TestPrivateType. 1))))
     (is (= 1 (.a (@#'->TestPrivateType 1))))))

#?(:clj
   (u/defmacro! test-square [o!x]
     `(* ~g!x ~g!x)))

#?(:clj
   (u/defmacro! test-swap-pair
     "Returns [b a], and `a` is evaluated first."
     [a b]
     `(let [~g!tmp ~a]
        [~b ~g!tmp])))

#?(:clj
   (deftest defmacro-bang
     (testing "o! arguments are evaluated once"
       (let [n (atom 0)]
         (is (= 9 (test-square (do (swap! n inc) 3))))
         (is (= 1 @n))))
     (testing "g! symbols are gensyms"
       (is (= [7 5] (let [tmp 5] (test-swap-pair tmp 7)))))
     (testing "the docstring is kept"
       (is (= "Returns [b a], and `a` is evaluated first."
              (:doc (meta #'test-swap-pair)))))))

;;;; Threading
;; ----------------------------------------------------------------- helpers

#?(:clj
   (do
     (def first-cfg {:pos :first :glue :plain :structural? false})
     (def last-cfg {:pos :last :glue :plain :structural? false})
     (def first+cfg (assoc first-cfg :structural? true))
     (def last+cfg (assoc last-cfg :structural? true))))

#?(:clj
   (defn- ex
     "Expands in this namespace, so that `map` etc. and our macros resolve.
      `expand` is private, so it is reached through its var."
     [cfg init forms]
     (binding [*ns* (the-ns 'oskarkv.utils-test)]
       (@#'u/expand cfg init forms))))

;; ------------------------------------------------------- exact expansions

#?(:clj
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
              (ex last-cfg 's '[distinct (map f)]))))))

#?(:clj
   (deftest dollar-in-args-may-start-but-not-continue-a-run
     (is (= '(clojure.core/let
              [$ (range 10)
               $ (filter odd? $)
               $ (clojure.core/sequence
                  (clojure.core/comp (map (fn* [p1] (- p1 (first $))))
                                     (map inc))
                  $)]
               $)
            (ex last-cfg
                '(range 10)
                '[(filter odd?)
                  (map (fn* [p1] (- p1 (first $))) $)
                  (map inc)])))))

#?(:clj
   (deftest number-expansion
     (is (= '(clojure.core/let [$ s $ (f $) $ (clojure.core/nth $ 3) $ (g $)] $)
            (ex first-cfg 's '[f 3 g])))
     (is (= '(clojure.core/let [$ s $ (f $) $ (clojure.core/nth $ 3) $ (g $)] $)
            (ex last-cfg 's '[f 3 g])))))

#?(:clj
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
              (ex first+cfg 's '[(when-lets [a 1 b 2] f)]))))))

#?(:clj
   (deftest fn-expansion
     (is (= '(clojure.core/fn
              [$]
              (clojure.core/let [$ (inc $) $ (inc $)] $))
            (@#'u/expand-fn first-cfg '[inc inc])))
     (is (= '(clojure.core/fn
              [$]
              (clojure.core/sequence (clojure.core/comp (map f) (filter g)) $))
            (@#'u/expand-fn last-cfg '[(map f) (filter g)])))
     (is (= '(clojure.core/fn [$] $) (@#'u/expand-fn first-cfg [])))))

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
  (is (thrown? #?(:clj IndexOutOfBoundsException :cljs js/Error)
               (->$ [1 2 3] 5))))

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

#?(:clj
   (def calls (atom [])))

#?(:clj
   (defn xf-log [tag]
     (map (fn [x] (swap! calls conj [tag x]) x))))

;; Registration has to happen before the first use is compiled, so it can't
;; live inside the deftest below.
#?(:clj
   (u/register-transducer! #'xf-log 1 :coll-arity? false))

#?(:clj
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
       (is (= [2 3] (->>$ [1 2] (map inc)))))))

(deftest some-family
  (is (nil? (some->$ nil inc)))
  (is (nil? (some->>$ nil (map inc) (filter odd?))))
  (is (nil? (some->$ {:a 1} :b inc)))
  (is (= '(3) (some->>$ [1 2] (map inc) (filter odd?))))
  (is (= 2 (some->$ [1 2 3] 1)))
  #?(:clj
     (testing "one guard in front of a fused run"
       (is (= '(clojure.core/let
                [$ s
                 $ (if (clojure.core/nil? $)
                     nil
                     (clojure.core/sequence
                      (clojure.core/comp (map f) (map g)) $))]
                 $)
              (ex (assoc last-cfg :glue :some) 's '[(map f) (map g)]))))))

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
  #?(:clj
     (testing "no fusion"
       (is (= '(clojure.core/let
                [$ s
                 $ (if t1 (map f $) $)
                 $ (if t2 (map g $) $)]
                 $)
              (ex (assoc last-cfg :glue :cond) 's '[t1 (map f) t2 (map g)]))))))

(deftest structural-forms-are-recognized-by-what-they-resolve-to
  (testing "a qualified head"
    (is (= 6 (+>$ 5 (u/when-lets [a 1] inc))))
    (is (= 6 (+>$ 5 (clojure.core/when true inc)))))
  (testing "a local with the name of a macro is an ordinary call"
    (let [when (fn [t _ x] [t x])]
      (is (= [:t 5] (+>>$ 5 (when :t inc)))))))

(deftest condp*-and-condf-behaviour
  (testing "condp*"
    (is (= 6 (+>$ 5 (u/condp* < $ 10 inc 3 dec))))
    (is (= 20 (+>$ 20 (u/condp* < $ 10 inc 3 dec))))
    (is (= 105 (+>$ 5 (u/condp* < $ 1 inc (+ 100)))))
    (is (= 1 (+>$ "abc" (u/condp* #(re-find %2 %1) $ #"b" :>> count)))))
  (testing "condf"
    (is (= 6 (+>$ 5 (u/condf $ neg? dec pos? inc))))
    (is (= 0 (+>$ 0 (u/condf $ neg? dec pos? inc))))
    (is (= "55" (+>$ 5 (u/condf $ pos? (str $ $) pos? inc))))
    (is (= "5!" (+>$ 5 (u/condf $ pos? (str "!") pos? inc))))
    (is (= "!5" (+>>$ 5 (u/condf $ pos? (str "!") pos? inc))))
    (is (= 10 (+>$ 0 (u/condf $ neg? dec (+ 10)))))
    (is (= [2 3] (+>>$ [1 2] (u/condf $ empty? (conj 0) seq (map inc) vec)))))
  (testing "condf with an object that is not $"
    (let [obj -1]
      (is (= 4 (+>$ 5 (u/condf obj neg? dec pos? inc))))
      (is (= "55" (+>$ 5 (u/condf obj neg? (str $ $) pos? inc))))
      (is (= 5 (+>$ 5 (u/condf obj pos? inc))) "no match keeps the value")
      (is (= 50 (+>$ 5 (u/condf obj pos? inc (* 10))))))))

(deftest fn-forms-are-called
  (is (= 3 (->$ 1 (fn [x] (+ x 2)))))
  (is (= 3 (->>$ 1 (fn [x] (+ x 2)))))
  (is (= 3 (->>$ 1 #(+ % 2))))
  (is (= 3 (->$ 1 (fn* [x] (+ x 2)))))
  (is (= [1 2] (->>$ [2 1] (sort) (fn [[a b]] [a b]))))
  (testing "an fn form that mentions $ is used as written"
    (is (= 11 ((->$ 1 (fn [x] (+ x $))) 10))))
  (testing "our fn macros are called too"
    (is (= [2 3] (->>$ [1 2] (fn->>$ (map inc) vec))))
    (is (= [2 3] (->$ [1 2] (fn->>$ (map inc) vec))))
    (is (= 4 (->>$ 1 (fn->$ inc (* 2)))))
    (is (= 6 (->$ 5 (fn+>$ (if (odd? $) inc dec)))))
    (is (= [2 3] (+>>$ [1 2] (fn+>>$ (when (seq $) (map inc)) vec))))
    (testing "and their $ is their own"
      (is (= 12 (->$ 5 (fn->$ (+ $ 1)) (* 2)))))))

#?(:clj
   (deftest fn-form-expansion
     (is (= '(clojure.core/let
              [$ s $ ((fn [x] x) $) $ ((fn* [p] p) $) $ ((fn->>$ (map f)) $)]
               $)
            (ex last-cfg 's '[(fn [x] x) (fn* [p] p) (fn->>$ (map f))])))))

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
    (is (= 4 (+>$ 5 (condp < 5 10 inc 3 dec))))
    (is (= 101 (+>$ 1 (condp < $ 10 inc 3 dec (+ 100)))))
    (is (= 1 (+>$ 1 (condp < $ 10 inc 3 dec))))
    (is (= 3 (+>$ 5 (condp < $ 10 (do inc inc) 3 (do dec dec))))))
  (testing "condp with :>> hands the predicate's result to the function"
    (is (= 1 (+>$ "abc" (condp re-find $ #"b" :>> count))))
    (is (= "abc" (+>$ "abc" (condp re-find $ #"z" :>> count))))))

#?(:clj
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
         (is (= 1 @log))))))

(deftest combined-families
  (is (= 11 (some+>$ 5 (if true inc dec) (when true inc) (+ 4))))
  (testing "stops at nil"
    (is (nil? (some+>$ {:a 1} (if true :b) inc))))
  (is (= '(3) (cond+>>$ [1 2] true (when (seq $) (map inc) (filter odd?)))))
  (is (= 1 (cond+>$ 1 false (if true inc)))))

(deftest fn-macros
  (is (= 3 ((fn->$ inc inc) 1)))
  (is (= '(3) ((fn->>$ (map inc) (filter odd?)) [1 2])))
  (is (= 1 ((fn->$) 1)))
  (testing "the argument is $"
    (is (= 8 ((fn->$ (+ $ $)) 4))))
  (testing "the + versions thread into structural forms"
    (is (= 14 ((fn+>$ (if (even? $) (+ 10) dec)) 4)))
    (is (= 2 ((fn+>$ (if (even? $) (+ 10) dec)) 3)))
    (is (= '(2 3) ((fn+>>$ (when (seq $) (map inc))) [1 2]))))
  (testing "the $ in a nested fn macro is its own"
    (is (= '(11 12) (->>$ [1 2] (map (fn->$ (+ $ 10))))))))

(deftest multi-binding-conditionals
  (testing "if-lets"
    (is (= 3 (if-lets [a 1 b 2] (+ a b) :no)))
    (is (= :no (if-lets [a 1 b nil] (+ a b) :no)))
    (is (= :no (if-lets [a 1 b false] [a b] :no)))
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

#?(:clj
   (defn- expansion-error
     "The message of the exception that `macroexpand-1` throws for `form`, or
      nil if it doesn't throw. The compiler wraps what the macro throws, so
      the message is the one of the cause, if there is one."
     [form]
     (try (macroexpand-1 form)
          nil
          (catch Exception e
            (ex-message (or (ex-cause e) e))))))

#?(:clj
   (deftest errors
     (is (re-find #"Expected test/form pairs"
                  (str (expansion-error `(u/cond->$ 1 true)))))
     (is (re-find #"Expected a test and one or two branches"
                  (str (expansion-error `(u/+>$ 1 (if true))))))
     (is (re-find #"cond requires an even number of forms"
                  (str (expansion-error `(u/+>$ 1 (cond a))))))
     (is (re-find #"even number of forms"
                  (str (expansion-error `(u/if-lets [a] 1 2)))))))

;; ---------------------------------------------------------------- consumers

#?(:clj
   (defn sum-all [coll]
     (reduce + 0 coll)))

;; As with transducers, registration has to come before the first use.
#?(:clj
   (u/register-consumer! #'sum-all 0))

#?(:clj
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
                 $ (clojure.core/sequence
                    (clojure.core/comp (map h) (map i)) $)]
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
              (ex (assoc last-cfg :glue :cond) 's '[t1 (map f) t2 vec]))))))

#?(:clj
   (defmacro same-as-lazy
     "Checks that a pipeline gives the same result as the lazy `->>`, for a few
      sources, including an empty one and nil."
     [& steps]
     `(doseq [src# [(range 10) [] [7] nil]]
        (is (= (->> src# ~@steps) (->>$ src# ~@steps)) ~(pr-str steps)))))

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

#?(:clj
   (defmacro runs-once
     "Checks that a consumer reads its source once: the transducer in front of
      it sees every item once, not twice."
     [& consumer]
     `(let [n# (atom 0)]
        (->>$ (range 10) (map (fn [x#] (swap! n# inc) x#)) ~@consumer)
        (is (= 10 @n#) ~(pr-str consumer)))))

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

#?(:clj
   (deftest custom-consumers
     (is (= 15 (->>$ (range 5) (map inc) sum-all)))
     (is (= '(clojure.core/let
              [$ s $ (sum-all (clojure.core/eduction (map f) $))]
               $)
            (ex last-cfg 's '[(map f) sum-all])))))

#?(:clj
   (deftest registration-docstrings
     (doseq [v [#'u/register-transducer! #'u/register-consumer!]]
       (is (every? #(<= (count %) 80) (str/split-lines (:doc (meta v))))
           (str v)))))

(deftest short-collections-give-nil
  (is (nil? (u/third [1 2])))
  (is (= 1 (count (u/third #{[1] [2] [3]})))
      "works on anything seqable, like `second`")
  (is (nil? (u/firstv [])))
  (is (nil? (u/random-pick {})))
  (is (nil? (u/infinite-random-seq []))))

(deftest reductionsr*-of-empty-is-nil
  (is (nil? (u/reductionsr* + [])))
  (is (= '(6 5 3) (u/reductionsr + [1 2 3]))))

(deftest merge-nested-map-onto-value
  (is (= {:a [1 {:b 2}]} (u/merge-nested vector {:a 1} {:a {:b 2}})))
  (is (= {:a 1} (u/merge-nested vector {:a 1} {:a nil}))))

(defrecord Pair [a b])

(deftest walk-with-state-keeps-records-and-lists
  (doseq [walk [u/postwalk-with-state u/prewalk-with-state]]
    ;; The class `Pair` is not mentioned, since re-evaluating the
    ;; `defrecord` in a REPL creates a new class, which `->Pair` uses but
    ;; an already compiled reference to `Pair` does not.
    (let [[_ result] (walk (fn [s x] [s x]) 0 (->Pair 1 '(2 3)))]
      (is (record? result))
      (is (= (->Pair 1 '(2 3)) result))
      (is (list? (:b result))))))

(deftest a-local-shadows-a-registered-function
  (let [map (fn [f coll] (mapv (comp f f) coll))]
    (is (= [3 4] (->>$ [1 2] (map inc) (map identity))))))
