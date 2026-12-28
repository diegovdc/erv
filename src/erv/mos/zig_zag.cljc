(ns erv.mos.zig-zag
  (:require
   [com.gfredericks.exact :as e]
   [erv.utils.core :refer [decompose-ratio period-reduce]]
   [erv.utils.exact :as exact.utils]))

(defn pattern-1-over-x
  [max-zig-zags x & {:keys [period] :or {period 2}}]
  (let [x (period-reduce period x)
        x (double (exact.utils/->native x))
        period (double (exact.utils/->native period))
        x (/ (Math/log x) (Math/log period))
        x (/ 1 x)]
    (->> (range max-zig-zags)
         (reduce (fn [acc _]
                   (let [x (last acc)
                         x (- x (int x))
                         x (/ 1 x)]
                     (conj acc x)))
                 [x])
         #_(filter #(>= % 1)))
    #_(log2 x)))

(comment
  (pattern-1-over-x 10 11/8))

(defn mediant
  [start-r end-r]
  (let [sr (decompose-ratio start-r)
        er (decompose-ratio end-r)]
    (e// (e/+ (:numer sr)
              (:numer er))
         (e/+ (:denom sr)
              (:denom er)))))

(comment
  (mediant 1/2 0))

(defn z
  [start-r end-r steps]
  (reduce (fn [acc _]
            (conj acc (mediant (last acc) end-r)))
          [start-r]
          (range steps)))

(defn- z-seq
  [start-r end-r steps]
  (->> (iterate (fn [r] (mediant r end-r)) start-r)
       (take (inc steps))))

(comment
  (z 1 0 3))

(defn zig-zag
  [max-zig-zags x & {:keys [period max-denom] :or {period 2}}]
  (let [step-pattern (pattern-1-over-x max-zig-zags x {:period period})
        max-denom* (when max-denom (exact.utils/->exact max-denom))]
    (->> step-pattern
         (reduce (fn [acc steps]
                   (let [start-r (last acc)
                         end-r (first (take-last 2 acc))
                         steps (int steps)
                         z* (if max-denom*
                              (take-while #(e/<= (:denom (decompose-ratio %)) max-denom*)
                                          (z-seq start-r end-r steps))
                              (z start-r end-r steps))]
                     (concat acc (drop 1 z*))))
                 [(exact.utils/->exact 0) (exact.utils/->exact 1)])
         (drop 1))))

(comment

  (zig-zag 10 5/4 {:max-denom 100})

  (->> (zig-zag 2 5/4)
       flatten
       (map (comp :denom decompose-ratio))
       (drop 1)))

(defn mos-sizes
  [ratio & {:keys [max-zig-zags
                   max-len
                   period
                   max-denom]
            :or {max-zig-zags 5
                 max-len 100
                 period 2}}]
  (->> (zig-zag max-zig-zags ratio {:period period
                                    :max-denom max-denom})
       flatten
       (map (comp exact.utils/->native :denom decompose-ratio))
       (drop 1)
       (take-while #(<= % max-len))))

(comment
  (mos-sizes 12071/5000)
  (mos-sizes 11461/10000)
  (mos-sizes 11/4)
  (zig-zag 5 11/8)
;; => ((1) (1/2 1/3) (2/5 3/7 4/9 5/11 6/13) (11/24))
  (require '[erv.mos.core :refer [gen->scale-data-vec]])
  (->> (gen->scale-data-vec 1.6189094 2
                               {:sizes (mos-sizes 5/4)})
       (map #(-> % :meta :size)))
  [2 3 4 7 10 13 16 19 22 25 28 31 59 87]

  (let [g (rationalize 1.085449605M)]
    (->> (gen->scale-data-vec g 2
                                 {:sizes (dedupe (mos-sizes g {:max-zig-zags 10}))})
         (map #(-> % :meta :size)))))
