(ns erv.mos.core
  "Public MOS API."
  (:require
   [erv.mos.degrees :as degrees]
   [erv.mos.ratios :as ratios]
   [erv.mos.submos :as submos]))

(defn make-mos
  "Generate the MOS interval sequences for a period and generator."
  [period generator]
  (degrees/make-mos period generator))

(defn make-all
  "Generate all sub-MOS entries for a MOS row and generator."
  ([generator mos]
   (submos/make-all generator mos))
  ([generator mos mos-to-exclude]
   (submos/make-all generator mos mos-to-exclude)))

(defn gen->scale-data-vec
  "Generate the vector of scale data maps for a generator and period."
  [gen period & args]
  (apply ratios/gen->scale-data-vec gen period args))
