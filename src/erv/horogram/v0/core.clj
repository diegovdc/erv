(ns erv.horogram.v0.core
  (:require [erv.utils.conversions :as convo]
            [erv.utils.core :refer [interval round2]]
            [quil.core :as q]
            [quil.middleware :as m]))

(defn draw-sector
  [cx cy inner-r outer-r start-angle end-angle color]
  (let [end-adjusted (if (< end-angle start-angle)
                       (+ end-angle (* 2 Math/PI))
                       end-angle) steps 30]
    (q/push-style)
    (apply q/fill color)
    (q/stroke 255)
    (q/stroke-weight 0.5)
    (q/begin-shape)
    (q/vertex (+ cx (* inner-r (q/cos start-angle)))
              (+ cy (* inner-r (q/sin start-angle))))
    (doseq [i (range (inc steps))]
      (let [theta (+ start-angle (* (/ i steps) (- end-adjusted start-angle)))
            x (+ cx (* outer-r (q/cos theta)))
            y (+ cy (* outer-r (q/sin theta)))]
        (q/vertex x y)))
    (doseq [i (range (inc steps))]
      (let [theta (- end-adjusted (* (/ i steps) (- end-adjusted start-angle)))
            x (+ cx (* inner-r (q/cos theta)))
            y (+ cy (* inner-r (q/sin theta)))]
        (q/vertex x y)))
    (q/end-shape :close)
    (q/pop-style)))

(defn draw-segment-lines [cx cy inner-r outer-r
                          {:keys [start-angle end-angle]
                           :as _interval-data}]
  ;; Draw white radial lines at the start and end angles for clarity
  (q/stroke 255)
  (q/stroke-weight 1)
  (q/line (+ cx (* inner-r (q/cos start-angle)))
          (+ cy (* inner-r (q/sin start-angle)))
          (+ cx (* outer-r (q/cos start-angle)))
          (+ cy (* outer-r (q/sin start-angle))))
  (q/line (+ cx (* inner-r (q/cos end-angle)))
          (+ cy (* inner-r (q/sin end-angle)))
          (+ cx (* outer-r (q/cos end-angle)))
          (+ cy (* outer-r (q/sin end-angle)))))

(defn ratio->radians
  ([ratio] (ratio->radians ratio 2))
  ([ratio period-ratio]
   (q/radians (- (* 360 (/ (convo/ratio->cents ratio)
                           (convo/ratio->cents period-ratio))) 90))))

(defn draw-segment
  [cx cy inner-r outer-r ring-width {:keys [start-angle end-angle color]
                                     :as _interval-data}]

  (draw-sector cx cy inner-r outer-r start-angle end-angle color))

(defn maybe-round-interval
  [interval*]
  (if (ratio? interval*)
    interval*
    (do
      (println "Rounding interval")
      (round2 5 interval*))))

(defn scale->intervals-data
  [period scale]
  (->> (concat scale
               [(first scale)])
       (partition 2 1)
       (mapv (fn [[a b]]
               (let [start-ratio (:bounded-ratio a)
                     end-ratio (:bounded-ratio b)]
                 {:start-ratio start-ratio
                  :end-ratio end-ratio
                  :interval (maybe-round-interval
                             (interval start-ratio (if (< end-ratio start-ratio)
                                                     (* end-ratio period)
                                                     end-ratio)))
                  :start-angle (ratio->radians start-ratio period) ; radians, 0 = right (3 o'clock)
                  :end-angle   (ratio->radians end-ratio period)})))))

(comment
  (map :interval (scale->intervals-data 2 scale)))

(defn add-interval-colors
  [intervals-data]
  (let [colors [[255 100 0] [0 100 255]]
        interval->color (->> intervals-data
                             (mapv :interval)

                             set
                             sort
                             (map-indexed (fn [i size] [size (nth colors i [0 0 0])]))
                             (into {}))]
    (mapv
     (fn [{:keys [interval] :as data}]
       (assoc data :color (interval->color interval)))
     intervals-data)
    ;; interval->color
    ))
(comment
  (->> scales
       (map
        #(->> %
              (scale->intervals-data period)
              (map :interval)
              set
              count))))

(comment
  (require '[erv.mos.v3.core :as mos.v3]
           '[erv.utils.conversions :refer [ratio->cents cents->ratio]])
  (require '[erv.mos.mos :as mos])
  (require '[erv.edo.core :as edo])
  (def scales (->> (mos/make 12 7)
                   (map #(:scale (edo/from-pattern %)))
                   (drop 1)))
  (def scales (->> (mos/make 53 24)
                   (map #(:scale (edo/from-pattern %)))
                   (drop 1)))
  (mos.v3/make)
  (/ (+ 1 (* 7 (rationalize 1.618)))
     (rationalize 1.618))
  (do
    (def period 2)
    (def scales (->>
                 (mos.v3/gen->mos-ratios #_13/11
                  #_(float (/ (rationalize 1.618)
                              (+ 1 (* 7 (rationalize 1.618)))))
                  (rationalize (round2 3 (cents->ratio (* 1200 (/ (rationalize 1.618)
                                                                  (+ 1 (* 7 (rationalize 1.618))))))))
                                         period
                                         800)
                 #_(take 20)
                 (mapv :scale))))
  (-> scales)
  (rationalize (round2 3 (cents->ratio (* 1200 (/ (rationalize 1.618)
                                                  (+ 1 (* 7 (rationalize 1.618))))))))
  (* 702 iphi)
  (ratio->cents (* 3/2 iphi))
  (def scale (-> (mos.v3/gen->mos-ratios 3/2 2)
                 (nth 4)
                 :scale))
  (scale->intervals-data 2 scale))

(defn draw-ring
  [cx cy inner-r outer-r ring-width period scale]
  (let [intervals-data (->
                        (scale->intervals-data period scale)
                        add-interval-colors)]
    (doseq [interval-data intervals-data]

      (draw-segment cx cy inner-r outer-r ring-width interval-data))
    (doseq [interval-data intervals-data]
      (draw-segment-lines cx cy inner-r outer-r interval-data))))

(defn draw-ring-labels [x y label]
  (q/fill [0 0 0]) ; white text
  (q/text-size 20)
  (q/text-align :left :center) ; maybe align so it's centered vertically and right-aligned to the offset line
  (q/text label x y))

(defn draw [{:keys [period scales]}]
  (q/background 0)
  ;; Coordinates
  (let [cx          400
        cy          400
        ring-width  (min 40
                         (- (/ cx (inc (count scales))) 1))]
    (doseq [[i scale] (map-indexed vector scales)]
      (let [inner-r     (* ring-width (inc i))
            outer-r     (+ inner-r ring-width)]
        ;; TODO pass in period and scale
        (draw-ring cx cy inner-r outer-r ring-width period scale)
        (draw-ring-labels (+ 5 cx) (- cy inner-r (/ ring-width 2)) (str (count scale)))))

    ;; Draw a white dot at the center (to show reference point)
    (q/stroke 255 255 255)
    (q/stroke-weight 3)
    (q/point cx cy)))

(comment
  (require '[erv.mos.mos :as mos]
           '[erv.mos.v3.core :refer [gen->mos-ratios]]
           '[erv.edo.core :as edo])
  (edo/from-pattern [2 2 1 2])
  (let [config {:period 2
                :scales (->> 2
                             (gen->mos-ratios (rationalize 1.618))
                             (map :scale)
                             (drop 1))}]
    (q/defsketch sector-test
      :title "Single Sector (45°)"
      :size [800 800]
      :settings (fn []
                  (q/pixel-density 2)
                  (q/smooth 8))
      :setup (fn []
               (q/frame-rate 1)
               (draw config)
               #_(q/save "phi-horogram.png"))
      :draw (fn [] (draw config))
      ;; :middleware [m/fun-mode]
      ))

  (let [period 2
        scales (->> (mos/make 12 7)
                    (map #(:scale (edo/from-pattern %)))
                    (drop 1))
        #_(->> (mos/make 53 24)
               (map #(:scale (edo/from-pattern %)))
               (drop 1))
        config {:scales scales :period period}]
    (println scales)
    ;; Start the sketch
    (q/defsketch sector-test
      :title "Single Sector (45°)"
      :size [800 800]
      :settings (fn []
                  (q/pixel-density 2)
                  (q/smooth 8))
      :setup (fn []
               (q/frame-rate 1)
               (draw config)
               #_(q/save "53_24-horogram.png"))
      :draw (fn [] (draw config))
      ;; :middleware [m/fun-mode]
      )))

(comment
  (q/defsketch sector-test
    :title "Single Sector (45°)"
    :size [400 400]
    :setup draw
    :middleware [m/fun-mode])

  (generate-horogram
   50
   [{:cents [0 600]
     :horogram/color [[255 0 0] [0 0 255]]}
    {:cents [0 300 600 900]
     :horogram/color [[255 255 0] [0 255 0] [0 255 255] [255 0 255]]}]
   :size 700
   :margin 30)
  (generate-horogram
   40                                  ; ring width in pixels
   [{:cents [0 600]
     :horogram/color [[255 0 0] [0 0 255]]} ; red then blue
    {:cents [0 300 600 900]
     :horogram/color [[255 255 0] [0 255 0] [0 255 255] [255 0 255]]}]
   :output "horogram.png"
   :size 600))
