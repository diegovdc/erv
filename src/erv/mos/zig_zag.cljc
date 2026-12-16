(ns erv.mos.zig-zag
  #?(:cljs   (:refer-clojure :exclude [> >= < <= = + - * /  -compare compare numerator denominator integer?
                                       mod rem quot even? odd? pos? zero? inc]))
  (:require
   #?(:cljs [com.gfredericks.exact :as e :refer [+ - / <=]])
   [erv.utils.core :refer [decompose-ratio]]))
(do
  (defn pattern-1-over-x
    [max-zig-zags x]
    (let [x (/ (Math/log x) (Math/log 2))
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
  (pattern-1-over-x 10 11/8))

(do
  (defn mediant
    [start-r end-r]
    (let [sr (decompose-ratio start-r)
          er (decompose-ratio end-r)]

      (/ (+ (:numer sr)
            (:numer er))
         (+ (:denom sr)
            (:denom er)))))

  (mediant 1/2 0))

(do
  (defn z
    [start-r end-r steps]
    (reduce (fn [acc _]
              (conj acc (mediant (last acc) end-r)))
            [start-r]
            (range steps)))
  (z 1 0 3))

(do
  (defn zig-zag
    [max-zig-zags x]
    (let [step-pattern (pattern-1-over-x max-zig-zags x)]
      (->> step-pattern
           (reduce (fn [acc steps]

                     (concat acc
                             (drop 1 (z (last acc)
                                        (first (take-last 2 acc))
                                        (int steps)))))
                   [0 1])
           (drop 1))))
  (zig-zag 2 5/4))
(->> (zig-zag 2 5/4)
     flatten
     (map (comp :denom decompose-ratio))
     (drop 1))

(defn mos-sizes
  [ratio & {:keys [max-zig-zags
                   max-len]
            :or {max-zig-zags 5
                 max-len 100}}]
  (->> (zig-zag max-zig-zags ratio)
       flatten
       (map (comp :denom decompose-ratio))
       (drop 1)
       (take-while #(<= % max-len))))

(comment
  (pattern-1-over-x 10 11/8)
  (mos-sizes 12071/5000)
  (mos-sizes 11461/10000)
  (mos-sizes 11/4)
  (zig-zag 5 11/8)
;; => ((1) (1/2 1/3) (2/5 3/7 4/9 5/11 6/13) (11/24))
  (require '[erv.mos.v3.core :as mos.v3])
  (->> (mos.v3/gen->mos-ratios 1.6189094 2
                               {:sizes (mos-sizes 5/4)})
       (map #(-> % :meta :size)))
  [2 3 4 7 10 13 16 19 22 25 28 31 59 87]

  (let [g (rationalize 1.085449605M)]
    (->> (mos.v3/gen->mos-ratios g 2
                                 {:sizes (dedupe (mos-sizes g {:max-zig-zags 10}))})
         (map #(-> % :meta :size)))))
