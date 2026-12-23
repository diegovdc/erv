(ns erv.utils.scale
  #?(:cljs (:refer-clojure :exclude [+ -  * / -  numerator denominator integer?
                                     mod rem quot even? odd?]))
  (:require
   #?(:cljs [com.gfredericks.exact :as e :refer [* + - - /]])
   [clojure.core :as core]
   [clojure.math.combinatorics :as combo]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [decompose-ratios interval lcm-of-list period-reduce
                           rotate wrap-at]]
   [erv.utils.exact :as exact.utils]
   [erv.utils.impl :as impl]
   [erv.utils.ratios :refer [interval-seq->ratio-stack normalize-ratios
                             ratios->scale ratios-intervals]]))

(def +degree #'impl/+degree)

(defn +cents
  "Add a :cents value to each note in `scale`."
  [scale]
  (map #(assoc % :cents (conv/ratio->cents (:bounded-ratio %)))
       scale))

(defn +degrees
  "Add :degree indices to the notes in the :scale of `scale-data`."
  [scale-data]
  (update scale-data :scale +degree))

(defn- native-ratio?
  [ratio]
  #?(:clj (float? ratio)
     :cljs (and (number? ratio)
                (not (exact.utils/exact? ratio)))))

(defn- multiply-ratio
  [ratio factor]
  (if (native-ratio? ratio)
    (core/* ratio (exact.utils/->native factor))
    (* ratio (exact.utils/->exact factor))))

(defn degree-stack
  "Generate a stack ratios from a single (degree) generator"
  [{:keys [scale gen offset]}]
  (sort-by :gen/index
           (loop
            [subset #{}
             ratio-subset #{}
             offset offset
             gen-index 0]
             (let [i (core/mod offset (count scale))
                   new-note (assoc (nth scale i)
                                   :gen/index gen-index)
                   ratio (:bounded-ratio new-note)]
               (if (ratio-subset ratio)
                 subset
                 (recur (conj subset new-note)
                        (conj ratio-subset ratio)
                        (core/+ offset gen)
                        (inc gen-index)))))))

(defn scale-intervals
  "Get the intervals of a scale"
  [scale]
  (let [sorted-scale (->> scale
                          (sort-by :bounded-ratio))
        last-interval [(last sorted-scale)
                       (update (first sorted-scale)
                               :bounded-ratio #(multiply-ratio %
                                                              (:bounding-period (first sorted-scale))))]]
    (->> sorted-scale
         (partition 2 1)
         (into [])
         (#(conj % last-interval))
         (map (fn [[a b]] (interval (:bounded-ratio a)
                                    (:bounded-ratio b)))))))

(defn tritriadic
  "Make a scale from stacking a triad three times.
  https://en.xen.wiki/w/Tritriadic_scale"
  ([triad-ratios] (tritriadic (exact.utils/->exact 2) triad-ratios))
  ([period triad-ratios]
   (let [triad-ratios (normalize-ratios period triad-ratios)]
     {:meta {:scale :tritriadic
             :triad-ratios triad-ratios}
      :scale  (ratios->scale period
                             (map #(* (last triad-ratios) %)
                                  (interval-seq->ratio-stack
                                   7
                                   (ratios-intervals triad-ratios))))})))

(defn scale->stacked-subscale
  "Make a scale from a stack of generator steps from a parent scale.
  Size defines the maximum number of notes, but these may be less due to duplications."
  [{:keys [scale gen offset size period]
    :or {size (count scale)
         period 2}}]
  (let [scale (-> {:scale scale
                   :gen gen
                   :offset offset}
                  degree-stack
                  scale-intervals
                  (->> (interval-seq->ratio-stack size)
                       (ratios->scale period))
                  distinct)]
    {:meta {:scale :stacked-subscale
            :period period
            :intervals (scale-intervals scale)
            :parent-scale scale
            :gen gen
            :starting-offset offset}
     :scale scale}))

(defn dedupe-scale
  "Remove duplicate notes from a scale. Uses `:bounded-ratio`"
  [scale]
  (->> scale
       (reduce (fn [{:keys [scale ratios] :as acc} note]
                 (if (ratios (:bounded-ratio note))
                   acc
                   {:scale (conj scale note)
                    :ratios (conj ratios (:bounded-ratio note))}))
               {:scale []
                :ratios #{}})
       :scale))

(defn- normalize-ratio
  [period ratio first-ratio]
  (period-reduce
   period
   (if (or (native-ratio? ratio)
           (native-ratio? first-ratio))
     (core// (exact.utils/->native ratio)
             (exact.utils/->native first-ratio))
     (/ ratio first-ratio))))

(defn rotate-scale
  [step scale]
  (let [scale* (map-indexed (fn [i n]
                              (cond-> (assoc n :rotated-scale/original-degree i)
                                (:ratio n) (assoc :rotated-scale/original-ratio (:ratio n))))
                            scale)
        period (-> scale first :bounding-period)
        rotation (rotate scale* step)
        first-ratio (-> rotation first :bounded-ratio)]
    (map (fn [n]
           (let [n* (update n :bounded-ratio
                           (fn [r] (normalize-ratio period r first-ratio)))]
             (if (:ratio n*)
               (assoc n* :ratio (:bounded-ratio n*))
               n*)))
         rotation)))

(defn cross-set
  [period & ratio-vecs]
  (let [scale (->> ratio-vecs
                   #?(:cljs (map (partial map exact.utils/->exact)))
                   (apply combo/cartesian-product)
                   (map #(apply * %))
                   flatten
                   (ratios->scale (exact.utils/->exact period))
                   dedupe-scale)]
    {:meta {:scale :cross-set
            :sets ratio-vecs
            :size (count scale)
            :period period}
     :scale scale}))

(defn find-subset-degrees
  [{:keys [scale subset-ratios max-missing-notes]
    :or {max-missing-notes 0}}]
  (let [scale-rotations (map (fn [i] (rotate-scale i scale))
                             (range (count scale)))
        subset-set (set subset-ratios)]
    (keep (fn [scale]
            (let [subscale (keep (fn [n]
                                   (when-let [matched-ratio (subset-set (:bounded-ratio n))]
                                     (assoc n :matched-ratio matched-ratio)))
                                 scale)
                  total-subset (count subset-set)
                  total-subscale (count subscale)]
              (when (core/<= (core/- total-subset total-subscale)
                             max-missing-notes)
                (let [degrees (map :rotated-scale/original-degree subscale)
                      matched-ratios (map :matched-ratio subscale)]
                  {:degrees degrees
                   :matched (core// total-subscale total-subset)
                   :subscale/matched-ratios matched-ratios}))))
          scale-rotations)))

(defn get-degrees
  [scale degrees]
  (keep #(wrap-at % scale) degrees))

(defn scale-steps->degrees
  "Convert a sequence of scale-steps defining a scale (e.g. [2 2 1 2 2 2 1]) into a sequence of degrees"
  ([scale-steps] (scale-steps->degrees scale-steps true))
  ([scale-steps remove-octave?]
   (->> scale-steps
        (reduce (fn [acc n] (conj acc (core/+ n (or (last acc) 0))))
                [0])
        (drop-last (if remove-octave? 1 0)))))

(def steps->degrees #'scale-steps->degrees)

(defn degrees->steps
  [scale-size degrees]
  (let [intervals-minus-rest
        (->> degrees
             sort
             (partition 2 1)
             (mapv (fn [[a b]] (- b a))))
        rest* (- scale-size (apply + intervals-minus-rest))]
    (conj intervals-minus-rest rest*)))

(defn ji-intervals->scale
  "Given a sequence of intervals, convert them into a scale."
  [intervals]
  (let [ratios (reduce
                (fn [acc interval]

                  (conj acc (* (last acc) interval)))
                [(exact.utils/->exact 1)]
                intervals)]
    (ratios->scale (last ratios) (drop-last ratios))))

(defn diamond
  [period factors]
  (let [factors (map exact.utils/->exact factors)
        scale (->> (combo/cartesian-product factors factors)
                   (mapv (fn [[a b]] (/ a b)))
                   (ratios->scale period)
                   dedupe-scale)]
    {:meta {:scale :diamond
            :factors factors
            :size (count scale)
            :period period}
     :scale scale}))

;; TODO add tests
;;
;;
;;
;;
;;
(defn proportional-difference
  "Returns the difference between the ratios if the chord is proportional, otherwiser returns `nil`"
  [ratios]
  (let [ratio-analysis (decompose-ratios ratios)
        lcm (lcm-of-list (mapv :denom ratio-analysis))]
    (->> ratio-analysis
         (mapv (fn [{:keys [denom numer]}]
                 (* numer (/ lcm denom))))
         sort
         (partition 2 1)
         (mapv (fn [[a b]] (- b a)))
         (#(when (apply = %) (first %))))))

(defn proportional-chords
  "Returns a map with keys `:by-notes` and `:by-degrees` with the notes or degrees that form proportional chords of a given size.
  The map groups these notes or degrees by the difference in beats common to them."
  [chord-size scale]
  (let [scale (+degree scale)
        proportional-chords-by-notes (->> (combo/combinations scale chord-size)
                                          (keep (fn [ns]
                                                  (when-let [diff (->> ns (mapv :ratio) proportional-difference)]
                                                    [diff ns]))))]
    {:by-notes (reduce
                (fn [acc [diff ns]]
                  (update acc diff (fnil conj []) (mapv :ratio ns)))
                {}
                proportional-chords-by-notes)
     :by-degrees (reduce
                  (fn [acc [diff ns]]
                    (update acc diff (fnil conj []) (mapv :degree ns)))
                  {}
                  proportional-chords-by-notes)}))
