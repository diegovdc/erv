(ns erv.edo.chords
  (:require
   [clojure.set :as set]
   [erv.utils.scale :refer [scale-steps->degrees]]))

(defn chords-in-pattern
  "Returns the chords in the pattern in two representations:
  The `:chromatic/degrees` which reference the scale at the lowest step level and
  the `:scale/degrees` which reference the actual degrees of a scale of length (count scale-steps)
  The first element of the chord in each `:degree` key is the root of the chord."
  [scale-steps chord-steps]
  (let [total-tones (apply + scale-steps)
        chromatic-degs (scale-steps->degrees scale-steps)
        chromatic->scale-degs (->> chromatic-degs
                                   (mapv (fn [i ch-deg] [ch-deg i])
                                         (range))
                                   (into {}))
        scale-degs-set (set chromatic-degs)
        chord-degrees (map
                       (fn [i]
                         (let [chromatic-degrees (mapv #(mod (+ % i) total-tones)
                                                       (scale-steps->degrees chord-steps))]
                           {:chromatic/degrees chromatic-degrees
                            :scale/degrees (mapv chromatic->scale-degs chromatic-degrees)}))
                       chromatic-degs)]
    (filter #(set/subset? (:chromatic/degrees %) scale-degs-set) chord-degrees)
    #_[chord-degrees]))

(chords-in-pattern [1 1 2 1 1 2 1 2] [4 4 3])
#_(chords-in-pattern [1 1 2 1 1 2 1 2] [4 5 2])
#_(scale-steps->degrees [1 1 2 1 1 2 1 2])
(map :scale/degrees (chords-in-pattern [1 1 2 1 1 2 1 2] [5 4 2]))
(chords-in-pattern [1 1 2 1 1 2 1 2] [5 4 2])
(chords-in-pattern [1 1 2 1 1 2 1 2] [4 4 3])

(scale-steps->degrees [4 4 3])
(scale-steps->degrees [5 4 2])
(do
  (defn chord-of-degree
    [degree scale-steps chord-steps])
  (chord-of-degree 0 [2 2 1 2 2 2 1] [4 3 5]))

(comment
  (require '[erv.utils.scale :refer [rotate-scale]]
           '[erv.utils.core :refer [rotate]])
  (map :scale/degrees (chords-in-pattern (rotate [1 1 2 1 1 2 1 2] 6) [5 4 2]))
  (map :scale/degrees (chords-in-pattern [1 1 2 1 1 2 1 2] [5 4 2])) ;; => ([0 4 7] [3 7 2] [5 0 3] [6 2 5])
  (map :chromatic/degrees (chords-in-pattern [1 1 2 1 1 2 1 2] [4 5 2]))  ;; => ([0 5 9] [4 9 2] [6 0 4] [8 2 6])
;; => ([0 4 9] [2 6 0] [4 8 2] [8 1 6])

  (->> [1 1 2 1 1 2 1 2]
       scale-steps->degrees
       (map #(-> (+ 2 %) (mod 11)))
       ((fn [degs] (map #(nth degs %) [5 0 3]))))

  (require '[erv.mos.submos :as submos])
  (->> (submos/make-all-submos (rotate [1 1 2 1 1 2 1 2] 0) 4)
       (filter :true-submos?)
       (filter #(= 3 (count (:pattern %))))
       first
       :submos
       #_(map :parent-degrees)))
