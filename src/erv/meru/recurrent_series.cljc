(ns erv.meru.recurrent-series
  (:require
   [erv.meru.utils :refer [get-convergence-double-with-precision]]))

(defn seq-ratios* [recurrent-seq]
  (->> recurrent-seq
       (partition 2 1)
       (map (fn [[a b]] (/ b a)))))

(defn seq-ratios [recurrent-seq]
  (->> recurrent-seq
       (partition 2 1)
       (map (fn [[a b]] (get-convergence-double-with-precision
                         11
                         (double (/ b a)))))))

(declare converges-at)

(defn converges-at
  "Returns the index at which the recurrent-seq converges."
  [recurrent-seq & {:keys [ignore-first]
                    :or {ignore-first 0}}]
  (->> recurrent-seq
       (drop ignore-first)
       seq-ratios
       (partition 5 1)
       (take-while (fn [ns] (apply not= ns)))
       count
       (+ ignore-first)))

(def scale-formulas
  {:fibonacci {:i1 1 :i2 2 :f +}
   :meta-pelog {:i1 1 :i2 3 :f +}
   :meta-slendro {:i1 2 :i2 3 :f +}})

(defn h [params seed]
  (let [[[x a] [y b]] (seq params)
        seed* (if (vector? seed) seed (vec seed))
        len (count seed*)
        xth (nth seed* (- len x))
        yth (nth seed* (- len y))]
    (conj seed* (+ (* a xth) (* b yth)))))

(defn gen-recurrent-series
  "Creates a recurrent integer sequence for the following formula Hn = (a*Hn-x) + (b*Hn-y)
  Config:
      - `:seed` A sequence of intergers to start the recurrent sequence.
      - `:formula` A keyword that should be contained in `scale-formulas`. It automatically provides the arguments below, so can be used in place of these.
        In case no `:formula` is used:
      - `:params` A map with two keys. The keys are the lag between the two members of the recurrent sequence, the values the multiplier (coefficient) of each member.    
         Asume that the `:params` map looks like this: {x a, y b}
         Then the formula looks like this:
           Hn = (a*Hn-x) + (b*Hn-y)
  
         For example on page 40 of https://anaphoria.com/merufour.pdf there is the Meta-Slendro formula:
           Hn = Hn-3 + Hn-2
         Then the `:params` map would be:
           {3 1, 2 1}
     - `end?` a predicate function that determines if the sequence generator should stop."
  [{:keys [seed formula params end? max-len] :as config}]
  (let [end?* (fn [loop-count _recurrent-seq] (> loop-count (or max-len 3000)))
        preset-config (get scale-formulas formula)
        config* (or preset-config config)
        seed*  (mapv #?(:clj bigint :cljs js/BigInt) seed)
        params* #?(:clj params
                    :cljs (into {} (map (fn [[lag coeff]]
                                          [lag (js/BigInt coeff)]))
                                params))
        h* (partial h (seq params*))
        series (loop [seq* seed*
                      loop-count 0]
                 (let [seq** (h* seq*)]
                   (cond
                     (end?* loop-count seq*) seq**
                     :else (recur seq** (inc loop-count)))))]
    series))

(defn recurrent-series
  "Creates a recurrent integer sequence and some data associated to it.
  Config:
      `:seed` A sequence of intergers to start the recurrent sequence.
      `:formula` A keyword that should be contained in `scale-formulas`. It automatically provides the arguments below, so can be used in place of these.
    In case no `:formula` is used:
      `:i1` The lowest index in the formula. - If this is confusing, read below.
      `:i2` The next index in the formula.
      `:f` The function to apply to these indexes (probably always, it will be +)


  For example on page 40 of https://anaphoria.com/merufour.pdf there is the Meta-Slendro formula:
  Hn-3 + Hn-2 = Hn
  `:i1` corresponds to 2, taken from Hn-2
  `:i2` corresponds to 3, taken from Hn-3."
  [{:keys [seed formula _i1 _i2 _f convergence-precision] :as config}]
  (let [preset-config (get scale-formulas formula)
        config* (or preset-config config)
        {:keys [i1 i2 f] :or {f +}} config*
        seed*  (mapv #?(:clj bigint :cljs js/BigInt) seed)
        _ (when (> i2 (count seed))
            (throw (ex-info "The `seed` size must be equal or greater than `i1`" config*)))
        _ (when (>= i1 i2)
            (throw (ex-info "`i2` must be greater than `i1`" config*)))
        [series converged?] (loop [seq* seed*
                                   a (first (take-last i1 seed))
                                   b (first (take-last i2 seed))
                                   loop-count 0]
                              (let [seq** (conj seq* (f a b))
                                    a* (first (take-last i1 seq**))
                                    b* (first (take-last i2 seq**))]
                                (cond
                                  (apply = (seq-ratios (take-last 6 seq**))) [seq** true]
                                  (> loop-count 3000) [seq** false]
                                  :else (recur seq** a* b* (inc loop-count)))))
        convergence-double (last (seq-ratios series))]
    {:seed seed
     :preset-formula formula
     :convergence-precision convergence-precision
     :convergence-double convergence-double
     :convergence-double-with-precision (get-convergence-double-with-precision
                                         convergence-precision
                                         convergence-double)
     :convergence (last (seq-ratios* series))
     :convergence-index (converges-at series)
     :reached-convergence? converged?
     :series series}))
(comment
  (do (def res (->> (range 2 100)
                    (pmap (fn [i2]
                            (pmap (fn [i1]
                                    (let [config {:seed (range 1 (inc i2))
                                                  :i1 i1 :i2 i2
                                                  :convergence-precision 4}]
                                      1
                                      (merge config  (select-keys (recurrent-series config)
                                                                  [:convergence-double
                                                                   :reached-convergence?]))))
                                  (range 1 i2))))
                    flatten))
      (count res))
  (->> res
       (filter :reached-convergence?)
       count)

  (def res-conv
    (->> res reverse
         (filter :reached-convergence?)
         (map #(dissoc % :seed))))
  (-> res-conv)

  (recurrent-series {:seed [1 1]
                     :i1 1
                     :i2 2})
  (recurrent-series {:seed (range 1 5) , :i1 3, :i2 4}))

(comment
  (->> '({:seed (-1 -3 5 7/2 5/3), :i1 1, :i2 3}
         #_{:seed (1 2 3), :i1 1, :i2 3}
         #_{:seed (1 2 3), :i1 2, :i2 3}
         #_{:seed (1 2 3 4), :i1 1, :i2 4}
         #_{:seed (1 2 3 4), :i1 2, :i2 4}
         #_{:seed (1 2 3 4), :i1 3, :i2 4})
       (map recurrent-series)
       (filter :reached-convergence?)
       #_(map :convergence)))

(comment
  (require '[erv.mos.core :refer [gen->scale-data-vec]])
  (def moses (->> res-conv
                  (map (fn [{:keys [convergence-double]}]
                         (->> (gen->scale-data-vec (rationalize convergence-double) {:max-len 2})
                              #_(#(nth % 7))
                              (map (comp (juxt :mos/pattern.name :mos/sL-ratio.float) :meta))
                              (filter (comp #(> 3 %) second)))))))

  (->> moses
       (drop 10)
       (take 10))

  ;; near 31edo
  {:i1 1,
   :i2 70,
   :convergence-precision 4,
   :convergence-double 1.04572603298,
   :reached-convergence? true}
  (->> (gen->scale-data-vec (rationalize 1.04572603298) {:max-len 2})
       (#(nth % 15))
       #_(map (comp :mos/pattern.name :meta))))
