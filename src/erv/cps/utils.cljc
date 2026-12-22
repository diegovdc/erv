(ns erv.cps.utils
  "Helpers for working with CPS scale data."
  (:require
   [clojure.math.combinatorics :as combo]
   [clojure.set :as set]
   [erv.utils.core :refer [wrap-at]]
   [erv.utils.scale :refer [+degree]]))

(def ^:private make-bounded-ratio->deg-map
  (memoize
   (fn [cps]
     (->> cps :scale
          (map-indexed #(assoc %2 :degree %1))
          (reduce #(assoc %1 (:bounded-ratio %2) (:degree %2)) {})))))

(def ^:private subcps-degrees*
  (memoize
   (fn [bounded-ratio->deg-map subcps]
     (map (comp bounded-ratio->deg-map :bounded-ratio)
          (:scale subcps)))))

(defn subcps-degrees
  "The subcps degrees relative to another cps.
  NOTE: if the subcps is not really a subset of the cps, then some degrees may be `nil`"
  [cps subcps]
  (let [ratio->deg-map (make-bounded-ratio->deg-map cps)]
    (subcps-degrees* ratio->deg-map subcps)))

(defn degree->note
  "Return a map from each degree to its note for the scale in `cps`."
  [cps]
  (->> cps :scale +degree
       (reduce (fn [m {:keys [degree] :as note}]
                 (assoc m degree note))
               {})))

(defn set->degrees
  "Return a map from each chord set to its degree in `cps`."
  [{:keys [scale] :as _cps}]
  (->> scale
       (map-indexed (fn [i {:keys [set]}] [set i]))
       (into {})))

(defn degree->sets
  "Return a map from each degree to the set of chord sets at that degree."
  [{:keys [scale] :as _cps}]
  (->> scale
       (map-indexed (fn [i {:keys [set]}] [i set]))
       (reduce (fn [m [deg set]] (update m deg (fnil conj #{}) set))
               {})))

(defn- set-d1-intersection?
  [set1 set2]
  (= 1 (count (set/difference set1 set2))))

(defn harmonic-sets
  "Return the harmonic chord sets for a degree of `cps`.

  A harmonic set is a set of notes where every pair of notes shares all but
  one of its factors."
  [{:keys [scale graphs] :as _cps} set-size degree]
  (let [degree* (wrap-at degree scale)
        degree-set (:set degree*)
        deg-edges-sets ((:simple graphs) degree-set)]
    (->> (combo/combinations deg-edges-sets (dec set-size))
         (map #(set (conj % degree-set)))
         (filter #(->> (combo/combinations % 2)
                       (map (partial apply set-d1-intersection?))
                       (every? true?)))
         set)))

(defn harmonic-set-degrees
  "Returns a list of harmonic sets (as degrees) for a specific degree of a cps
  A harmonic set is a set where all notes are connected with any other by all of its factors except one."
  [cps set-size degree]
  (let [sets (harmonic-sets cps set-size degree)
        set->degree (set->degrees cps)]
    (sort (map (comp #(into [] %)
                     sort
                     (partial map set->degree))
               sets))))
