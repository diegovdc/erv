(ns erv.mos.degrees
  "From http://anaphoria.com/wilsonintroMOS.html

  A Moment of Symmetry is a scale that consists of:
  1. A generator (of any size, for example a 3/2 or a fifth in 12 equal
     temperament) which is repeatedly superimposed but reduced within
  2. An Interval of Equivalence commonly called a period (of any size, for
     example most commonly an octave).
  3. A Moment of Symmetry is formed where each scale degree or scale unit size
     will be represented by no more than two sizes and two sizes only
     (Large = L and small = s).
  4.The relative number of L and s intervals is coprime, i.e. they share no
    common factors other than 1.
  5. The numerator (generator) and denominator (period) representing MOS are
     also co-prime."
  (:require
   [erv.utils.core :refer [coprime?]]
   [erv.utils.exact :as exact.utils]
   [taoensso.timbre :as timbre]))

(do
  ;; TODO, find a proper name and move to utils; called `degs->scale` in mawra.core
  (defn get-diffs [points]
    (->> (partition 2 1 points)
         (mapv (fn [[a b]] (- b a)))))
  (get-diffs (range 12)))

(defn get-mos-points [period generator]
  (loop [mos-points [0]]
    (let [next-point (mod (+ (last mos-points) generator) period)]
      (if-not (= 0 next-point)
        (recur (conj mos-points next-point))
        (conj mos-points period)))))

(get-mos-points 12 5)

(defn degree-mos?
  [intervals]
  (and (<= (count (set intervals)) 2)
       (->> intervals frequencies vals (map exact.utils/->exact) (apply coprime?))))

(defn ^:deprecated mos?
  [intervals]
  (degree-mos? intervals))

(defn mos-points->mos
  [mos-points]
  (->> (drop-last 1 mos-points)
       (reduce
        (fn [{:keys [moses waiting]} point]
          (let [points (into [] (sort (concat waiting (last moses) [point])))
                intervals (get-diffs points)]
            (cond
              (= #{1 2} (set intervals)) ;; NOTE Do we really not want any more MOS?
              (reduced {:moses (conj moses points) :waiting []})

              (degree-mos? intervals)
              {:moses (conj moses points) :waiting []}
              :else
              {:moses moses :waiting (conj waiting point)})))
        {:moses [] :waiting [(last mos-points)]})
       :moses
       ;; The next line would add the scale of only intervals of size 1,
       ;; we probably don't have any use for it.
       (#(conj % (range (count mos-points))))))

(comment (make-mos 12 5))

(defn mos-as-intervals [mos] (mapv get-diffs mos))

(def make-mos
  (memoize
   (fn [period generator]
     (let [true-mos? (coprime? (exact.utils/->exact period)
                               (exact.utils/->exact generator))]
       (when-not true-mos?
         (timbre/warn "The generated data is not a true MOS because the period (" period ") and generator (" generator ") are not coprime."))
       (with-meta
         (->> (get-mos-points period generator)
              mos-points->mos
              mos-as-intervals)
         {:true-mos? true-mos?})))))

(def make #'make-mos)
