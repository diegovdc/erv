(ns erv.meru.difference-tones
  (:require [clojure.string :as str]
            [erv.beating-analyzer.v1 :refer [get-beat-data]]
            [erv.meru.recurrent-series :as meru.rs]
            [erv.utils.conversions :as conv]
            [erv.utils.core :refer [prime-factors]]
            [erv.utils.ratios :refer [ratios->scale]]))

(defn difference-tones
  "Given some `max-len` (i.e. the scale size) for a recurrent series it will return a series of vectors (rows)
  of the difference tones in the series, by different intervals. Inspired in some of Wilson's papers.
  cf. https://anaphoria.com/proportionaltriads.pdf page 21c"
  [{:keys [seed params max-len] :as rs-params}]
  (let [recseq (meru.rs/gen-recurrent-series (assoc rs-params :max-len 1000))
        diff-tones (fn [interval]
                     [(dec interval)
                      (->> recseq
                           (partition interval 1)
                           (map (fn [tones]
                                  (let [b (last tones)
                                        a (first tones)]
                                    (- b a))))
                           (take max-len))])]
    (with-meta (mapv diff-tones (range 2 (inc max-len)))
      {:recseq recseq
       :rs-params rs-params})))
(comment
  (difference-tones
   {:seed [1 1 1]
    :params {3 1, 1 1}
    :max-len 12}))
(defn prime-factors* [x]
  (if (zero? x) []
      (prime-factors (abs x))))

(defn- analyze-diff-tones
  [{:keys [seed params max-len drop-first period] :as rs-params
    :or {drop-first 0
         period 2}}]
  (let [series (meru.rs/gen-recurrent-series (update rs-params :max-len + drop-first))
        recseq (drop drop-first series)
        ->factors (fn [ns] (map (fn [n]
                                  (->> n
                                       prime-factors*
                                       ((fn [xs] (if (empty? xs) (list period) xs)))
                                       (map #(if (= period %) 1 %))
                                       (apply *)))
                                ns))
        rs-factors (->factors series)
        rs-factor-set (set rs-factors)
        resonating-factors (->> rs-params
                                difference-tones
                                (mapcat (comp ->factors second))
                                (filter rs-factor-set)
                                set sort
                                (str/join " "))
        diff-tones-factors (->> rs-params
                                difference-tones
                                (map (fn [[intvl diff-tones]]
                                       (let [factors (->factors diff-tones)]
                                         (str/join " " factors)))))]
    [(str/join " | " (map (fn [x] (format "%s-%s" x (str/join "." (prime-factors (abs x))))) rs-factors))
     (->> recseq
          ratios->scale
          (map (comp int conv/ratio->cents :ratio))
          (str/join " "))
     #_rs-factors
     diff-tones-factors
     (str "Resonating Factors: " resonating-factors)]))

(comment
  (require '[clojure.pprint :as pprint])
  (pprint/pprint
   (analyze-diff-tones
    {:seed [1 -1 1] ;; [7 7 7 ] es interesante
     :params {3 2, 1 1}
     :max-len 12
     :drop-first 5})))

(comment
;;;;;;;;;;;;;;;;;;
  ;; TODO: An alternative way of analysing based on get-beat-data. This analyses difference tones across the spectrum of the "notes" not just between fundamentals.
;;;;;;;;;;;;;;;;;;

  (def series (meru.rs/gen-recurrent-series {:seed (repeat 7 1)
                                             :params {7 1, 2 3}}))
  (def pf (memoize prime-factors))
  (def series-factors (set (take 70 (map pf series))))
  (-> series-factors)
  (-> series)
  (let [ratios (->> series
                    (drop 20)
                    (take 40)
                    (ratios->scale)
                    (map :ratio))]
    (->> (get-beat-data 2 1
                        (range 1 5)
                        ratios
                        {:max-beat-freq 40})

         (map (comp :numer :beat-freq.factors))
         (filter series-factors))))
