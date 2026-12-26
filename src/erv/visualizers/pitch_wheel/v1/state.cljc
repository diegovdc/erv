(ns erv.visualizers.pitch-wheel.v1.state
  (:require
   [erv.constant-structures.core :refer [analyze]]
   [erv.utils.conversions :as convo]
   [erv.utils.core :refer [period-reduce]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :refer [ratios->scale]]))

(defn ratio->radians
  ([ratio] (ratio->radians ratio 2))
  ([ratio period-ratio]
   (let [degrees (- (* 360 (/ (convo/ratio->cents ratio)
                              (convo/ratio->cents period-ratio))) 90)]
     #?(:clj (Math/toRadians degrees)
        :cljs (* degrees (/ Math/PI 180))))))

(def additional-note-color [0 255 0])

(def default-background-color [0 0 0])
(def default-line-color [255 255 255])

(defn scale+added-notes
  "`scale` is a scale, added notes is a vector of numbers"
  [scale added-notes]
  scale
  #_(->> scale
         (group-by :bounded-ratio)
         (map #(-> % second first))
         (concat (map
                  #(assoc {:color additional-note-color}
                          :bounded-ratio %)
                  added-notes))
         (sort-by :bounded-ratio)))

(defn make-arcs
  [analysis period]
  (->> analysis
       :intervals
       (mapcat (fn [[_ {:keys [intervals]}]]
                 (map
                  (fn [{:keys [steps interval]}]
                    {:start (ratio->radians (first interval) period)
                     :end (ratio->radians (second interval) period)
                     :steps steps})
                  intervals)))))

(defn- native-ratio
  [ratio]
  (when (some? ratio)
    (exact/->native ratio)))

(defn- same-ratio?
  [ratio-a ratio-b]
  (if (and (some? ratio-a) (some? ratio-b))
    (== (native-ratio ratio-a) (native-ratio ratio-b))
    (= ratio-a ratio-b)))

(defn concat-scales
  [& scales]
  (->> (flatten scales)
       (sort-by (fn [note]
                  [(native-ratio (:bounded-ratio note))
                   (:scale-order note)]))
       (reduce (fn [scale note]
                 (let [last-note (last scale)]
                   (if (and (same-ratio? (:bounded-ratio last-note)
                                         (:bounded-ratio note))
                            (same-ratio? (:bounding-period last-note)
                                         (:bounding-period note)))
                     scale
                     (conj scale note))))
               [])))

(defn- ratio->display
  [ratio]
  #?(:clj (str ratio)
     :cljs (if (exact/exact? ratio)
             (exact/exact->string ratio)
             (str ratio))))

(defn- cents->label
  [cents]
  #?(:clj (format "%.2f" cents)
     :cljs (.toFixed cents 2)))

(defn- note-label
  [note fallback]
  (if (contains? note :label)
    (:label note)
    fallback))

(defn- interval-cents
  [note-cents period]
  (if (seq note-cents)
    (let [period-cents (convo/ratio->cents period)
          end-cents (concat (rest note-cents)
                            [(+ (first note-cents) period-cents)])]
      (mapv (fn [start end] (- end start)) note-cents end-cents))
    []))

(defn- interval-angles
  [note-angles]
  (let [n (count note-angles)]
    (if (zero? n)
      []
      (mapv (fn [i]
              (let [start (nth note-angles i)
                    end (if (< (inc i) n)
                          (nth note-angles (inc i))
                          (+ (first note-angles) (* 2 Math/PI)))]
                (/ (+ start end) 2)))
            (range n)))))

(defn make-state
  [{:keys [scale-data ratios period added-notes analyze-cs? text-type
           label-size virtual-lines background-color line-color]
    :or {added-notes []
         virtual-lines []
         label-size 16}}]
  (let [period (or period (-> scale-data :meta :period) 2)
        scale (if scale-data
                (->> scale-data :scale)
                (ratios->scale period ratios))
        text-type (or text-type :ratios)
        scale+added-notes* (concat-scales scale added-notes)
        note-angles (mapv #(ratio->radians (:bounded-ratio %) period)
                          scale+added-notes*)
        note-cents (mapv #(convo/ratio->cents (:bounded-ratio %))
                         scale+added-notes*)
        virtual-line-angles (mapv #(ratio->radians (:bounded-ratio %) period)
                                  virtual-lines)
        interval-cents* (interval-cents note-cents period)
        arcs (when analyze-cs?
               (let [analysis (-> (analyze scale+added-notes*) :non-cs-intervals)]
                 (vec (make-arcs analysis period))))]
    {:scale scale
     :period period
     :added-notes added-notes
     :scale+added-notes scale+added-notes*
     :virtual-lines virtual-lines
     :virtual-line-angles virtual-line-angles
     :background-color (or background-color default-background-color)
     :line-color (or line-color default-line-color)
     :note-angles note-angles
     :note-cents note-cents
     :note-labels
     (mapv (fn [note cents]
             (note-label note
                         (if (= text-type :cents)
                           (cents->label cents)
                           (ratio->display
                            (period-reduce period (:bounded-ratio note))))))
           scale+added-notes*
           note-cents)
     :text-type text-type
     :label-size label-size
     :interval-cents interval-cents*
     :interval-labels (mapv cents->label interval-cents*)
     :interval-angles (interval-angles note-angles)
     :played-notes {}
     :analyze-cs? analyze-cs?
     :arcs (or arcs [])
     :total-arcs (count arcs)
     :max-arcs 100}))
