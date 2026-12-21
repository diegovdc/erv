(ns erv.visualizers.played-notes
  (:require
   [erv.utils.exact :as exact]))

(defn- normalize-ratio
  [ratio]
  #?(:clj ratio
     :cljs (if (exact/exact? ratio)
             ratio
             (exact/->exact ratio))))

(defn add-played-ratio*
  [lattice-data {:keys [_group-id ratio _color]
                 :as ratio-data}]
  (let [ratio (normalize-ratio ratio)]
    (update-in
     lattice-data
     [:played-notes ratio]
     (fn [data]
       (->> ((fnil conj []) data ratio-data)
            (map-indexed (fn [i ratio-data] (assoc ratio-data :index i)))
            (into []))))))

(defn add-played-ratio
  [lattice-atom {:keys [_group-id _ratio _color]
                 :as ratio-data}]
  (swap! lattice-atom add-played-ratio* ratio-data))

(defn remove-first [pred coll]
  (let [[pre post] (split-with (comp not pred) coll)]
    (concat pre (rest post))))

(defn remove-played-ratio*
  [lattice-data {:keys [group-id ratio]
                 :as _ratio-data}]
  (let [ratio (normalize-ratio ratio)]
    (update-in
     lattice-data
     [:played-notes ratio]
     (fn [data]
       (->> data
            (remove-first #(= (:group-id %) group-id))
            (map-indexed (fn [i ratio-data] (assoc ratio-data :index i)))
            (into []))))))

(defn remove-played-ratio
  [lattice-atom {:keys [_group-id _ratio]
                 :as ratio-data}]
  (swap! lattice-atom remove-played-ratio* ratio-data))

(defn remove-all-played-ratios
  [lattice-atom]
  (swap! lattice-atom assoc :played-notes {}))
