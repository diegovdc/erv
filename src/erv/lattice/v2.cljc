(ns erv.lattice.v2
  #?(:cljs (:refer-clojure :exclude [/ +]))
  (:require
   [erv.utils.core :refer [period-reduce]]
   #?(:cljs [com.gfredericks.exact :as e :refer [/ +]])
   [erv.utils.exact :as exact.utils]
   [erv.utils.ratios :refer [analyze-ratio]]))

(def base-coords
  "By Kraig Grady"
  {1 {:x 0 :y 0}
   2 {:x 0 :y 0}
   3 {:x 40 :y 0}
   5 {:x 0 :y -40}
   7 {:x 13 :y -11}
   11 {:x -14 :y -18}
   13 {:x -8 :y -4}
   17 {:x -5 :y -32}
   19 {:x 7 :y -25}
   23 {:x 20 :y -6}})

(defn make-coords [base-coords numerator-factors denominator-factors]
  (let [numer-coords (reduce (fn [{:keys [x y]} factor]
                               (when-not (get base-coords factor)
                                 (throw (ex-info "Missing ratio in base-coords"
                                                 {:factor factor
                                                  :base-coords base-coords})))
                               (let [x* (get-in base-coords [factor :x])
                                     y* (get-in base-coords [factor :y])]
                                 {:x (clojure.core/+ x x*)
                                  :y (clojure.core/+ y y*)}))
                             {:x 0 :y 0}
                             (map exact.utils/->native numerator-factors))]
    (reduce (fn [{:keys [x y]} factor]
              {:x (- x (get-in base-coords [factor :x]))
               :y (- y (get-in base-coords [factor :y]))})
            numer-coords
            (map exact.utils/->native denominator-factors))))

(defn ratio->lattice-point
  [ratio base-coords]
  (let [ratio (if (string? ratio)
                (exact.utils/parse-ratio ratio)
                ratio)
        {:keys [numerator denominator numer-factors denom-factors]} (analyze-ratio ratio)]
    {ratio {:ratio ratio
            :numerator numerator
            :denominator denominator
            :numer-factors numer-factors
            :denom-factors denom-factors
            :coords (make-coords base-coords numer-factors denom-factors)}}))

(defn get-point-data-difference
  "`factor-type` should be `:numer-factors` or `:denom-factors`"
  [period point-data1 point-data2 factor-type]
  (let [ratio-freqs1 (->> point-data1 factor-type (remove #(= period %)) frequencies)
        ratio-freqs2 (->> point-data2 factor-type (remove #(= period %)) frequencies)
        factors-set (set (keys (merge ratio-freqs1 ratio-freqs2)))]
    (reduce (fn [acc factor]
              (assoc acc factor (#?(:clj Math/abs :cljs js/Math.abs)
                                 (- (ratio-freqs1 factor 0)
                                    (ratio-freqs2 factor 0)))))
            {}
            factors-set)))

(comment
  (get-point-data-difference
   2
   {:ratio 15/8, :numerator 15, :denominator 8, :numer-factors [3 5], :denom-factors [2 2 2], :coords {:x 40, :y -40}}
   {:ratio 2, :numerator 2, :denominator 1, :numer-factors [2], :denom-factors [], :coords {:x 0, :y 0}}
   :numer-factors))

(defn custom-connection?
  [period point-data1 point-data2 custom-edges]
  (when (seq custom-edges)
    (let [r1 (->> point-data1 :ratio (period-reduce period))
          r2 (->> point-data2 :ratio (period-reduce period))]
      (custom-edges
       (period-reduce period (/ r1 r2))))))

(comment
  (custom-connection?
   2
   {:ratio 15/8
    :numerator 15
    :denominator 8
    :numer-factors [3 5]
    :denom-factors [2 2 2]
    :coords {:x 40 :y -40}}
   {:ratio 2
    :numerator 2
    :denominator 1
    :numer-factors [2]
    :denom-factors []
    :coords {:x 0 :y 0}}
   #{15/8}))

(defn make-connection
  [diff-count-set connections-set period point-data1 point-data2 custom-edges]
  (let [diffs (partial get-point-data-difference
                       period
                       point-data1
                       point-data2)
        get-diff-count (comp #(apply clojure.core/+ %) vals)
        num-diff  (diffs :numer-factors)
        denom-diff (diffs :denom-factors)
        diff (diff-count-set (clojure.core/+ (get-diff-count num-diff)
                                             (get-diff-count denom-diff)))

        custom? (custom-connection? period point-data1 point-data2 custom-edges)]

    (if (or diff custom?)
      (let [points #{(:ratio point-data1)
                     (:ratio point-data2)}]
        (conj connections-set
              (with-meta points
                {:diff diff
                 :single-factor-diff? (boolean (or (when diff (<= diff 1))
                                                   custom?))
                 :custom-connection custom?
                 :num-diff num-diff
                 :denom-diff denom-diff})))
      connections-set)))

(comment
  (make-connection
   #{0 1}
   #{#{3/2 2} #{3/2 15/8}}
   2
   {:ratio 15/8
    :numerator 15
    :denominator 8
    :numer-factors [3 5]
    :denom-factors [2 2 2]
    :coords {:x 40 :y -40}}
   {:ratio 2
    :numerator 2
    :denominator 1
    :numer-factors [2]
    :denom-factors []
    :coords {:x 0 :y 0}}
   #{15/8})
  (connect-nodes
   2
   (combine-nodes
    (->> [2 3/2 15/8]
         (map #(ratio->lattice-point % base-coords))
         (into {})))
   {:custom-edges #{15/8}}))

(defn combine-nodes [coords-data]
  (->> (for [[r1 d1] coords-data
             [r2 d2] coords-data]
         (when-not (= r1 r2)
           [d1 d2]))
       (remove nil?)
       (reduce (fn [acc [r d]]
                 (update acc r conj d))
               {})))

(defn ref-ratio-in-ratio-edges?
  [ref-ratio ratio-edges]
  (->> ratio-edges
       (filter #(% ref-ratio))
       first
       boolean))

(defn- node-distance
  [period point-data1 point-data2]
  (let [num-diff (get-point-data-difference period point-data1 point-data2
                                            :numer-factors)
        denom-diff (get-point-data-difference period point-data1 point-data2
                                              :denom-factors)]
    (clojure.core/+ (reduce clojure.core/+ 0 (vals num-diff))
                    (reduce clojure.core/+ 0 (vals denom-diff)))))

(defn- connected-at-d1?
  [period custom-edges point-data1 point-data2]
  (or (<= (node-distance period point-data1 point-data2) 1)
      (custom-connection? period point-data1 point-data2 custom-edges)))

(defn- node-orphan?
  [nodes period custom-edges ratio node]
  (not (some (fn [[other-ratio other-node]]
               (and (not= ratio other-ratio)
                    (connected-at-d1? period custom-edges node other-node)))
             nodes)))

(defn- first-orphan
  [nodes period custom-edges]
  (->> nodes
       (sort-by (comp exact.utils/->native key))
       (some (fn [[ratio node]]
               (when (node-orphan? nodes period custom-edges ratio node)
                 [ratio node])))))

(defn- nearest-nodes
  [nodes period ratio node]
  (let [distances (->> nodes
                       (keep (fn [[other-ratio other-node]]
                               (when (not= ratio other-ratio)
                                 [other-node
                                  (node-distance period node other-node)])))
                       vec)
        min-distance (when (seq distances)
                       (apply min (map second distances)))]
    (if min-distance
      (->> distances
           (filter (fn [[_ distance]] (= distance min-distance)))
           (mapv first))
      [])))

(defn- update-signature
  [signature factor delta]
  (let [count* (clojure.core/+ (get signature factor 0) delta)]
    (if (zero? count*)
      (dissoc signature factor)
      (assoc signature factor count*))))

(defn- effective-factors
  [period node]
  (let [period-factor (exact.utils/->native period)
        add-factor (fn [signature factor delta]
                     (let [factor (exact.utils/->native factor)]
                       (if (= factor period-factor)
                         signature
                         (update-signature signature factor delta))))]
    (reduce (fn [signature factor]
              (add-factor signature factor -1))
            (reduce (fn [signature factor]
                      (add-factor signature factor 1))
                    {}
                    (:numer-factors node))
            (:denom-factors node))))

(defn- signature->ratio
  [period signature]
  (let [product (fn [factors]
                  (reduce clojure.core/* 1 factors))
        numerator (product
                   (mapcat (fn [[prime exponent]]
                             (when (pos? exponent) (repeat exponent prime)))
                           signature))
        denominator (product
                     (mapcat (fn [[prime exponent]]
                               (when (neg? exponent)
                                 (repeat (- exponent) prime)))
                             signature))
        ratio (exact.utils/parse-ratio (str numerator "/" denominator))]
    (period-reduce period ratio)))

(defn- signature-path
  [from-signature to-signature]
  (let [primes (->> (concat (keys from-signature) (keys to-signature))
                    distinct
                    sort)]
    (reduce (fn [path prime]
              (let [target (get to-signature prime 0)]
                (loop [path path
                       current (get (peek path) prime 0)]
                  (if (= current target)
                    path
                    (let [delta (if (< current target) 1 -1)
                          next-signature (update-signature (peek path) prime delta)]
                      (recur (conj path next-signature)
                             (clojure.core/+ current delta)))))))
            [from-signature]
            primes)))

(defn- add-virtual-path
  [nodes base-coords period from-node to-node]
  (let [path (signature-path (effective-factors period from-node)
                             (effective-factors period to-node))]
    (reduce (fn [nodes intermediate-ratio]
              (if (contains? nodes intermediate-ratio)
                nodes
                (let [node-data (get (ratio->lattice-point intermediate-ratio base-coords)
                                     intermediate-ratio)]
                  (assoc nodes intermediate-ratio
                         (assoc node-data :virtual true)))))
            nodes
            (->> path
                 rest
                 butlast
                 (map #(signature->ratio period %))))))

(defn- add-virtual-nodes
  [period custom-edges base-coords nodes]
  (loop [nodes nodes]
    (if-let [[ratio node] (first-orphan nodes period custom-edges)]
      (let [targets (nearest-nodes nodes period ratio node)
            nodes* (reduce (fn [nodes target]
                             (add-virtual-path nodes base-coords period node target))
                           nodes
                           targets)]
        (if (> (count nodes*) (count nodes))
          (recur nodes*)
          nodes))
      nodes)))

(defn connect-nodes
  [period combined-nodes
   & {:keys [custom-edges]
      :or {custom-edges #{}}}]
  (loop [combined-nodes* combined-nodes
         edges #{}
         distances-set #{0 1}]
    (if-not (seq combined-nodes*)
      edges
      (let [[ref-node ns] (first combined-nodes*)
            max-distance (apply max distances-set)
            updated-edges (reduce
                           (fn [edges* node]
                             (make-connection distances-set
                                              edges*
                                              period
                                              ref-node
                                              node
                                              custom-edges))
                           edges
                           ns)]
        (if
         (and (not (ref-ratio-in-ratio-edges? (:ratio ref-node) updated-edges))
              (<= max-distance (count combined-nodes)))
          (recur combined-nodes* edges #{(inc max-distance)})

          (recur (rest combined-nodes*) updated-edges #{0 1}))))))

(defn ^:export ratios->lattice-data
  "Build lattice data for a sequence of ratios.

  Ratios may be exact values or ratio strings. Native non-integer numbers
  cannot be decomposed into integer prime factors. When `:virtual-nodes` is
  true (the default), virtual nodes are inserted so automatic connections can
  be made at a single-factor difference."
  ([base-coords ratios
    & {:keys [custom-edges period virtual-nodes]
       :or {custom-edges #{}
            period 2
            virtual-nodes true}}]
   (let [period (exact.utils/->exact period)
         custom-edges (->> custom-edges
                           (map #(if (string? %)
                                   (exact.utils/parse-ratio %)
                                   %))
                           set)
         coords-data-map (->> ratios
                              (map #(ratio->lattice-point % base-coords))
                              (into {})
                              (#(if virtual-nodes
                                  (add-virtual-nodes period custom-edges base-coords %)
                                  %)))
         coords-data (vals coords-data-map)
         coords (->> coords-data
                     (map :coords))
         min-x (->> coords (map :x) (apply min))
         max-x (->> coords (map :x) (apply max))
         min-y (->> coords (map :y) (apply min))
         max-y (->> coords (map :y) (apply max))
         edges (->> coords-data-map
                    combine-nodes
                    (#(connect-nodes period % {:custom-edges custom-edges}))
                    (map (fn [ratios]
                           (with-meta
                             (map (comp :coords coords-data-map) ratios)
                             (meta ratios)))))]
     {:period period
      :min-x min-x
      :max-x max-x
      :min-y min-y
      :max-y max-y
      :data coords-data
      :edges edges})))

(comment
  (ratios->lattice-data base-coords #_["1/1" "15/14" "5/4" "10/7" "3/2" "12/7"]
                        (map exact.utils/parse-ratio ["1/1"
                                                      "80/77"
                                                      "12/11"
                                                      "8/7"
                                                      "96/77"
                                                      "10/7"
                                                      "16/11"
                                                      "120/77"
                                                      "12/7"
                                                      "20/11"])))

(defn swap-coords
  [coords coord-pairs]
  (reduce (fn [coords [prime1 prime2]]
            (assoc coords
                   prime1 (coords prime2)
                   prime2 (coords prime1)))
          coords
          coord-pairs))

(comment
  (ratios->lattice-data base-coords 3 [3/2 9/8 2/1])
  (ratios->lattice-data (swap-coords base-coords [[2 3]])
                        3
                        [1 3/2 9/8 2/1 3/1])
  (ratios->lattice-data base-coords '("1/1" "15/14" "5/4" "10/7" "3/2" "12/7"))
  :rcf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; * Coordinate generator
;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def golden-ratio (clojure.core// (clojure.core/+ 1 (Math/sqrt 5)) 2))

(defn frac [x] (- x (Math/floor x)))

(defn coordinate-for-generator
  "gen-idx: 0‑based index in the generator list (excluding the period).
   Returns {:x x :y y} with y ≤ 0 for all generators (except the first hardcoded)."
  [gen-idx step]
  (cond
    (= gen-idx 0) {:x step :y 0}        ; first generator → +x axis
    (= gen-idx 1) {:x 0 :y (- step)}    ; second generator → –y axis
    :else
    (let [i        (- gen-idx 1)               ; i=1 for gen-idx=2 (prime 7)
          phase    (- (* 0.25 golden-ratio) 1) ; shift so i=1 gives angle –45°
          angle    (- (* Math/PI (frac (clojure.core// (clojure.core/+ i phase) golden-ratio))))
          radius   (* step (clojure.core// gen-idx (clojure.core/+ gen-idx 2)))] ; grows smoothly to step
      {:x (* radius (Math/cos angle))
       :y (* radius (Math/sin angle))})))            ; always negative for gen-idx≥2

(defn gen-coords
  "subgroup: vector of primes (e.g. [2 3 5 7])
   period   : the prime that acts as the period (must be in subgroup)
   step     : visual scaling factor"
  [period step subgroup]
  (let [generators (remove #{period} subgroup)
        gen-coords (map-indexed (fn [idx p] [p (coordinate-for-generator idx step)])
                                generators)]
    (into {}
          (concat [[1 {:x 0 :y 0}]
                   [period {:x 0 :y 0}]]
                  gen-coords))))
