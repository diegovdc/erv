(ns erv.meru.difference-tones
  (:require [clojure.string :as str]
            [erv.meru.recurrent-series :as meru.rs]
            [erv.utils.conversions :as conv]
            [erv.utils.core :refer [prime-factors]]
            [erv.utils.ratios :refer [ratios->scale]]))

(meru.rs/gen-recurrent-series
 {:seed [1 1 1]
  :params {3 1, 1 1}
  :max-len 12})

(do
  (defn difference-tones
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

  (difference-tones
   {:seed [1 1 1]
    :params {3 1, 1 1}
    :max-len 12}))

(do
  (defn analyze-diff-tones
    [{:keys [seed params max-len drop-first] :as rs-params
      :or {drop-first 0}}]
    (let [recseq (drop drop-first (meru.rs/gen-recurrent-series (update rs-params :max-len + drop-first)))
          ->factors (fn [ns] (map (fn [n]
                                    (->> n
                                         prime-factors
                                         ((fn [xs] (if (empty? xs) '(2) xs)))
                                         (map #(if (= 2 %) 1 %))
                                         (apply *)))
                                  ns))
          rs-factors (->factors recseq)
          rs-factor-set (set rs-factors)
          diff-tones-factors (->> rs-params
                                  difference-tones
                                  (map (fn [[intvl diff-tones]]
                                         (let [factors (->factors diff-tones)]
                                           (str/join " " (map (fn [f]
                                                                (if (rs-factor-set f)
                                                                  (str "*" f "*")
                                                                  f))
                                                              factors))))))]
      [(str/join " | " (map (fn [x] (format "%s-%s" x (str/join "." (prime-factors x)))) rs-factors))
       (->> recseq
            ratios->scale
            (map (comp int conv/ratio->cents :ratio))
            (str/join " "))
       #_rs-factors
       diff-tones-factors]))

  (clojure.pprint/pprint
   (analyze-diff-tones
    {:seed [1 -1 1] ;; [7 7 7 ] es interesante
     :params {3 2, 1 1}
     :max-len 12
     :drop-first 5})))
