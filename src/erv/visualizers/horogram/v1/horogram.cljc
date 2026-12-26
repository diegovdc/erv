(ns erv.visualizers.horogram.v1.horogram
  "Single-sector horogram rendering.

  A horogram is drawn from a vector of scale-data maps, each of which is shaped
  like the data returned by `erv.cps.core/make` or one element of
  `erv.mos.core/gen->scale-data-vec`: `{:meta {...} :scale [...]}`. Each scale
  becomes one ring of angular intervals."
  (:require [erv.utils.conversions :as convo]
            [erv.utils.core :refer [round2]]
            [erv.utils.exact :as exact]
            [quil.core :as q :include-macros true]
            [com.gfredericks.exact :as e]))

(defonce ^:private horograms
  (atom {}))

(def ^:private default-background-color
  [30 0 30])

(def ^:private default-line-color
  [255 255 255])

(def ^:private label-outline-offsets
  [[-1 0] [1 0] [0 -1] [0 1] [-1 -1] [1 -1] [-1 1] [1 1]])

(defn- draw-sector
  ([cx cy inner-r outer-r start-angle end-angle color]
   (draw-sector cx cy inner-r outer-r start-angle end-angle color nil nil))
  ([cx cy inner-r outer-r start-angle end-angle color border-color]
   (draw-sector cx cy inner-r outer-r start-angle end-angle color border-color nil))
  ([cx cy inner-r outer-r start-angle end-angle color border-color line-width]
   (let [end-adjusted (if (< end-angle start-angle)
                        (+ end-angle (* 2 Math/PI))
                        end-angle)
         steps 30]
     (q/push-style)
     (apply q/fill color)
     (apply q/stroke (or border-color default-line-color))
     (q/stroke-weight (or line-width 0.5))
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
     (q/pop-style))))

(defn- draw-segment-lines
  ([cx cy inner-r outer-r interval-data]
   (draw-segment-lines cx cy inner-r outer-r interval-data nil nil))
  ([cx cy inner-r outer-r
    {:keys [start-angle end-angle]
     :as _interval-data}
    border-color]
   (draw-segment-lines cx cy inner-r outer-r
                       _interval-data border-color nil))
  ([cx cy inner-r outer-r
    {:keys [start-angle end-angle]
     :as _interval-data}
    border-color
    line-width]
   ;; Draw radial lines at the start and end angles for clarity.
   (apply q/stroke (or border-color default-line-color))
   (q/stroke-weight (or line-width 1))
   (q/line (+ cx (* inner-r (q/cos start-angle)))
           (+ cy (* inner-r (q/sin start-angle)))
           (+ cx (* outer-r (q/cos start-angle)))
           (+ cy (* outer-r (q/sin start-angle))))
   (q/line (+ cx (* inner-r (q/cos end-angle)))
           (+ cy (* inner-r (q/sin end-angle)))
           (+ cx (* outer-r (q/cos end-angle)))
           (+ cy (* outer-r (q/sin end-angle))))))

(defn- ratio->radians
  ([ratio] (ratio->radians ratio 2))
  ([ratio period-ratio]
   (let [degrees (- (* 360 (/ (convo/ratio->cents ratio)
                              (convo/ratio->cents period-ratio))) 90)]
     #?(:clj (Math/toRadians degrees)
        :cljs (* degrees (/ Math/PI 180))))))

(defn- draw-segment
  ([cx cy inner-r outer-r interval-data]
   (draw-segment cx cy inner-r outer-r interval-data nil nil))
  ([cx cy inner-r outer-r {:keys [start-angle end-angle color]
                           :as _interval-data}
    border-color]
   (draw-segment cx cy inner-r outer-r _interval-data border-color nil))
  ([cx cy inner-r outer-r {:keys [start-angle end-angle color]
                           :as _interval-data}
    border-color
    line-width]
   (draw-sector cx cy inner-r outer-r start-angle end-angle color
                border-color line-width)))

(defn- ratio<
  [a b]
  #?(:clj (< a b)
     :cljs (if (and (exact/exact? a) (exact/exact? b))
             (e/< a b)
             (< (exact/->native a) (exact/->native b)))))

(defn- ratio-interval
  [a b]
  #?(:clj (/ b a)
     :cljs (if (and (exact/exact? a) (exact/exact? b))
             (e// b a)
             (/ (exact/->native b) (exact/->native a)))))

(defn- ratio-times
  [a b]
  #?(:clj (* a b)
     :cljs (cond
             (and (exact/exact? a) (exact/exact? b)) (e/* a b)
             (exact/exact? a) (if (int? b)
                                (e/* a (exact/->exact b))
                                (* (exact/->native a) (exact/->native b)))
             :else (* (exact/->native a) (exact/->native b)))))

(defn- maybe-round-interval
  [interval*]
  (if (exact/exact? interval*)
    interval*
    (round2 5 interval*)))

(defn- scale->intervals-data
  [period scale]
  (->> (concat scale
               [(first scale)])
       (partition 2 1)
       (mapv (fn [[a b]]
               (let [start-ratio (:bounded-ratio a)
                     end-ratio (:bounded-ratio b)
                     end-ratio* (if (ratio< end-ratio start-ratio)
                                  (ratio-times end-ratio period)
                                  end-ratio)]
                 {:start-note a
                  :end-note b
                  :start-ratio start-ratio
                  :end-ratio end-ratio
                  :interval (maybe-round-interval
                             (ratio-interval start-ratio end-ratio*))
                  :start-angle (ratio->radians start-ratio period)
                  :end-angle   (ratio->radians end-ratio period)})))))

(def default-interval-colors
  "Default palette used by `add-interval-colors` and the MOS L/s helper.

  A two-interval scale uses the first two colors in small/large order."
  [[255 135 60] [0 140 255] [0 190 190] [255 80 150]
   [0 180 80] [190 60 220] [230 200 0] [140 200 60]])

(defn- add-interval-colors
  "Assign deterministic colors to distinct interval sizes.

  A two-interval scale uses the first two colors (small and large); additional
  interval sizes get extra palette colors rather than black."
  [intervals-data]
  (let [interval->color (->> intervals-data
                             (mapv :interval)
                             set
                             (sort-by convo/ratio->cents)
                             (map-indexed (fn [i size]
                                            [size (nth default-interval-colors
                                                       (mod i (count default-interval-colors)))]))
                             (into {}))]
    (mapv
     (fn [{:keys [interval] :as data}]
       (assoc data :color (interval->color interval)))
     intervals-data)))

(defn scale->default-colors
  "Return the default interval-size colors for `scale` in interval order."
  ([scale] (scale->default-colors 2 scale))
  ([period scale]
   (mapv :color (add-interval-colors (scale->intervals-data period scale)))))

(defn ls-patterns->base-colors
  "Build a base-cell-colors scheme from ordered MOS L/s pattern strings.

  Accepts `{:L-color ..., :s-color ..., :Ls-patterns ...}` where the patterns
  are strings such as `Ls` and `LLs`. Defaults follow the default interval-size
  coloring: `s` uses palette color 0 and `L` uses palette color 1."
  [{:keys [L-color s-color Ls-patterns]}]
  (let [L-color (or L-color (nth default-interval-colors 1))
        s-color (or s-color (nth default-interval-colors 0))]
    (mapv
     (fn [pattern]
       (when-not (string? pattern)
         (throw (ex-info "Each Ls pattern must be a string"
                         {:pattern pattern})))
       (mapv (fn [ch]
               (case ch
                 \L L-color
                 \s s-color
                 (throw (ex-info "Ls patterns may contain only L and s"
                                 {:pattern pattern
                                  :character ch}))))
             pattern))
     Ls-patterns)))

(defn- normalize-base-cell-colors
  [base-cell-colors]
  (mapv vec (or base-cell-colors [])))

(defn- apply-cell-colors
  [intervals-data cell-colors]
  (if (seq cell-colors)
    (mapv (fn [i interval-data]
            (if-let [color (get cell-colors i)]
              (assoc interval-data :color color)
              interval-data))
          (range)
          intervals-data)
    intervals-data))

(defn- prepare-ring
  "Compute and cache a ring's interval geometry/default colors once."
  [ring]
  (if (contains? ring :intervals-data)
    ring
    (assoc ring :intervals-data
           (-> (scale->intervals-data (or (:period ring) 2) (:scale ring))
               add-interval-colors))))

(defn- draw-ring-intervals
  ([cx cy inner-r outer-r intervals-data base-colors cell-colors border-color]
   (draw-ring-intervals cx cy inner-r outer-r intervals-data base-colors
                        cell-colors border-color nil))
  ([cx cy inner-r outer-r intervals-data base-colors cell-colors border-color
    line-width]
   (let [intervals-data (-> intervals-data
                            (apply-cell-colors base-colors)
                            (apply-cell-colors cell-colors))]
     (doseq [interval-data intervals-data]
       (draw-segment cx cy inner-r outer-r interval-data border-color line-width))
     (doseq [interval-data intervals-data]
       (draw-segment-lines cx cy inner-r outer-r interval-data border-color
                           line-width)))))

(defn- draw-ring
  ([cx cy inner-r outer-r period scale]
   (draw-ring cx cy inner-r outer-r period scale nil))
  ([cx cy inner-r outer-r period scale cell-colors]
   (draw-ring-intervals cx cy inner-r outer-r
                        (-> (scale->intervals-data period scale)
                            add-interval-colors)
                        nil
                        cell-colors
                        nil)))

(defn- draw-ring-border
  ([cx cy inner-r outer-r border-color]
   (draw-ring-border cx cy inner-r outer-r border-color nil))
  ([cx cy inner-r outer-r border-color line-width]
   (q/push-style)
   (q/no-fill)
   (apply q/stroke border-color)
   (q/stroke-weight (or line-width 1))
   (q/ellipse cx cy (* 2 inner-r) (* 2 inner-r))
   (q/ellipse cx cy (* 2 outer-r) (* 2 outer-r))
   (q/pop-style)))

(defn- draw-ring-labels
  ([x y label]
   (draw-ring-labels x y label nil))
  ([x y label outline-color]
   (q/text-size 20)
   (q/text-align :left :center) ; align so vertically centered at the offset line
   (when outline-color
     (apply q/fill outline-color)
     (doseq [[dx dy] label-outline-offsets]
       (q/text label (+ x dx) (+ y dy))))
   (q/fill [0 0 0]) ; black text
   (q/text label x y)))

(defn- scale-period
  [scale-data]
  (or (get-in scale-data [:meta :period])
      (get-in scale-data [:meta :edo/period])
      2))

(defn- normalize-rings
  "Accept either `:scales` (a vector of scales) or `:scale-data` (a vector of
  scale-data maps) and return rings with their effective periods."
  [{:keys [scales scale-data period]}]
  (let [scale-data (if (map? scale-data) [scale-data] scale-data)]
    (cond
      (seq scales)
      (mapv (fn [scale]
              {:scale scale
               :scale-data scale
               :period (or period 2)})
            scales)

      (seq scale-data)
      (mapv (fn [data]
              {:scale (:scale data)
               :scale-data data
               :period (or period (scale-period data) 2)})
            scale-data)

      :else [])))

(defn- horogram-layout
  [rings width height]
  (let [cx (/ width 2)
        cy (/ height 2)
        radius (min cx cy)
        ring-width (max 1 (min 40 (/ (- radius 10) (inc (count rings)))))]
    {:cx cx :cy cy :ring-width ring-width}))

(defn- draw
  "Draw a horogram from its state map.

  The radius is derived from the current Quil canvas width and height, so the
  same drawing function works for resizable windows."
  [{:keys [rings background-color base-cell-colors cell-colors
           ring-border-colors ring-label-outline-colors line-color
           line-width] :as state}]
  (apply q/background (or background-color default-background-color))
  (let [line-color (or line-color default-line-color)
        rings (mapv prepare-ring (or rings (normalize-rings state)))
        {:keys [cx cy ring-width]} (horogram-layout rings (q/width) (q/height))
        ring-radii (fn [i]
                     (let [inner-r (* ring-width (inc i))]
                       [inner-r (+ inner-r ring-width)]))]
    ;; Draw all ring cells first.
    (doseq [[i {:keys [intervals-data]}] (map-indexed vector rings)]
      (let [[inner-r outer-r] (ring-radii i)]
        (draw-ring-intervals cx cy inner-r outer-r intervals-data
                             (get base-cell-colors i)
                             (get cell-colors i)
                             (or (get ring-border-colors i) line-color)
                             line-width)))
    ;; Redraw custom ring boundaries on top of all cells so an outer ring
    ;; cannot obscure an inner ring's selected border.
    (doseq [[i _] (map-indexed vector rings)]
      (when-let [border-color (get ring-border-colors i)]
        (let [[inner-r outer-r] (ring-radii i)]
          (draw-ring-border cx cy inner-r outer-r border-color line-width))))
    ;; Labels are last so borders and label outlines stay legible.
    (doseq [[i {:keys [scale]}] (map-indexed vector rings)]
      (let [[inner-r _] (ring-radii i)]
        (draw-ring-labels (+ 5 cx)
                          (- cy inner-r (/ ring-width 2))
                          (str (count scale))
                          (get ring-label-outline-colors i))))
    ;; Reference point at the center.
    (apply q/stroke line-color)
    (q/stroke-weight 3)
    (q/point cx cy)))

(defn- horogram-title
  [id title]
  (or title
      (when id
        (if (or (keyword? id) (symbol? id))
          (name id)
          (str id)))
      "horogram"))

(defn- horogram-state
  [{:keys [id title scale-data scales rings period width height
           background-color base-cell-colors cell-colors
           ring-border-colors ring-label-outline-colors line-color line-width
           on-click on-right-click]}]
  (let [rings (->> (or rings
                       (normalize-rings {:scales scales
                                         :scale-data scale-data
                                         :period period}))
                   (mapv prepare-ring))]
    {:id id
     :title title
     :rings rings
     :width width
     :height height
     :background-color (or background-color default-background-color)
     :line-color (or line-color default-line-color)
     :line-width line-width
     :base-cell-colors (normalize-base-cell-colors base-cell-colors)
     :cell-colors (or cell-colors {})
     :ring-border-colors (or ring-border-colors {})
     :ring-label-outline-colors (or ring-label-outline-colors {})
     :on-click on-click
     :on-right-click on-right-click}))

(defn- request-redraw!
  [applet]
  (q/with-sketch applet
    (q/redraw)))

(defn- set-window-title!
  [applet title]
  #?(:clj (try
            (.setTitle (.getSurface applet) title)
            (catch Exception _ nil))
     :cljs nil))

(defn- draw-state!
  [state-atom]
  (let [{:keys [save-path] :as state} @state-atom]
    (draw state)
    (when save-path
      (q/save save-path)
      (swap! state-atom dissoc :save-path))))

(defn- ring-hit
  [rings width height x y]
  (let [layout (horogram-layout rings width height)
        {:keys [cx cy ring-width]} layout
        dx (- x cx)
        dy (- y cy)
        distance (Math/sqrt (+ (* dx dx) (* dy dy)))]
    (some (fn [i]
            (let [inner-r (* ring-width (inc i))
                  outer-r (+ inner-r ring-width)]
              (when (and (>= distance inner-r) (<= distance outer-r))
                {:ring-index i
                 :ring (nth rings i)
                 :layout layout})))
          (range (count rings)))))

(defn- normalize-angle
  [theta]
  (if (< theta (- (/ Math/PI 2)))
    (+ theta (* 2 Math/PI))
    theta))

(defn- cell-hit
  [ring layout x y]
  (let [{:keys [cx cy]} layout
        theta (normalize-angle (Math/atan2 (- y cy) (- x cx)))
        intervals (or (:intervals-data ring)
                      (scale->intervals-data (or (:period ring) 2)
                                             (:scale ring)))]
    (some (fn [[i interval]]
            (let [start (:start-angle interval)
                  end (:end-angle interval)
                  end (if (< end start) (+ end (* 2 Math/PI)) end)]
              (when (and (>= theta start) (< theta end))
                {:cell-index i
                 :interval interval})))
          (map-indexed vector intervals))))

(defn- handle-click-at!
  [{:keys [rings cell-colors on-click on-right-click]} width height x y button]
  (when-let [{:keys [ring-index ring layout]}
             (ring-hit rings width height x y)]
    (case button
      :right (when on-right-click
               (on-right-click {:index ring-index
                                :scale-data (:scale-data ring)}))
      :left (when on-click
              (when-let [{:keys [cell-index interval]}
                         (cell-hit ring layout x y)]
                (on-click {:index ring-index
                           :scale-data (:scale-data ring)
                           :note {:color (get-in cell-colors [ring-index cell-index])
                                  :index cell-index}
                           :cell-index cell-index})))
      nil)))

(defn- handle-click!
  [state-atom button]
  (handle-click-at! @state-atom
                    (q/width) (q/height)
                    (q/mouse-x) (q/mouse-y)
                    button))

(defn draw-horogram
  "Create or update a horogram sketch and return its state atom.

  `:scales` is a vector of scales (each a sequence of degree maps, for example
  the `:scale` values from `gen->scale-data-vec`). `:scale-data` is an alternative
  vector of scale-data maps. Each scale becomes a ring. With `:scale-data`, the
  metadata's `:period` (or `:edo/period`) supplies the default period.

  Options:
    :id          registry key; defaults to `::horogram`
    :scales      vector of scales
    :scale-data  alternative vector of scale-data maps
    :period      optional period override for all rings
    :title       optional override; defaults to the id's name, or \"horogram\"
    :width       initial canvas width (default 800)
    :height      initial canvas height (default 800)
    :frame-rate  draw loop rate (default 1)
    :background-color RGB vector (default [30 0 30])
    :line-color  RGB vector for default cell borders, radial lines, and the
                 center reference point (default [255 255 255])
    :line-width  stroke width in pixels for cell borders, radial lines, and
                 ring borders; when omitted, keeps the original per-element
                 widths (0.5 for cell borders, 1 for radial/ring lines)
    :base-cell-colors vector of per-ring vectors of per-cell RGB colors;
                     cells without a color use the default interval-size color
    :ring-border-colors map of ring-index to RGB color; colors that ring's
                     cell borders and circumference
    :ring-label-outline-colors map of ring-index to RGB color; draws an
                     outline around that ring's number label
    :on-click       left-click callback on a cell; receives
                    {:index :scale-data :note {:color :index} :cell-index}
    :on-right-click right-click callback on a ring; receives
                    {:index :scale-data}
    :on-close       callback invoked after the sketch closes or
                    `close-horogram!` is called
    :host           ClojureScript canvas host element or id

  Existing sketches are reused by `:id`; their state atom is updated and a
  redraw is requested. Base colors are positional per ring/cell. Color
  precedence is transient `set-cell-color` override, then base color, then
  default interval-size color. Omitting `:base-cell-colors` clears base colors;
  use `set-base-cell-colors` for a base-only update that preserves overrides.
  Omitted ring border and label outline maps also clear those styles; use
  `set-ring-border-color` and `set-ring-label-outline-color` for incremental
  updates."
  [{:keys [scales               ;; at least one of :scales or :scale-data
           scale-data           ;; at least one of :scales or :scale-data
           id                   ;; optional
           period               ;; optional
           title                ;; optional
           width                ;; optional
           height               ;; optional
           frame-rate           ;; optional
           background-color     ;; optional
           line-color           ;; optional
           line-width           ;; optional
           base-cell-colors     ;; optional
           ring-border-colors   ;; optional
           ring-label-outline-colors ;; optional
           on-click             ;; optional
           on-right-click       ;; optional
           on-close             ;; optional
           host]                ;; optional (required by Quil in ClojureScript)
    :or {width 800 height 800 frame-rate 1 on-close (fn [])}}]
  (let [id (or id ::horogram)
        title (horogram-title id title)
        state (horogram-state {:id id
                               :title title
                               :scale-data scale-data
                               :scales scales
                               :period period
                               :width width
                               :height height
                               :background-color background-color
                               :line-color line-color
                               :line-width line-width
                               :base-cell-colors base-cell-colors
                               :ring-border-colors ring-border-colors
                               :ring-label-outline-colors ring-label-outline-colors
                               :on-click on-click
                               :on-right-click on-right-click})
        existing (get @horograms id)
        previous-title (some-> (:data-atom existing) deref :title)
        closed? (atom false)
        close! (fn []
                 (when (compare-and-set! closed? false true)
                   (swap! horograms dissoc id)
                   (on-close)))
        pressed-button (atom nil)
        data-atom (if existing
                    (do
                      (reset! (:data-atom existing) state)
                      (:data-atom existing))
                    (atom state))
        applet (or (:applet existing)
                   (q/sketch
                    :title title
                    :size [width height]
                    :features [:resizable]
                    :host host
                    :settings (fn []
                                (q/pixel-density 2)
                                (q/smooth 8))
                    :setup (fn []
                             (q/frame-rate frame-rate))
                    :draw (fn []
                            (draw-state! data-atom))
                    ;; Processing can reset mouseButton before mouseClicked
                    ;; fires, so remember the button on press.
                    :mouse-pressed (fn [& _]
                                     (reset! pressed-button (q/mouse-button)))
                    :mouse-clicked (fn [& _]
                                     (handle-click! data-atom
                                                    (or (q/mouse-button)
                                                        @pressed-button)))
                    :on-close close!))]
    (when-not applet
      (throw (ex-info "Could not create horogram sketch. In ClojureScript, :host is required."
                      {:id id})))
    (when-not existing
      (swap! horograms assoc id {:data-atom data-atom
                                 :applet applet
                                 :close! close!}))
    (when existing
      (when (not= previous-title title)
        (set-window-title! applet title))
      (request-redraw! applet))
    data-atom))

(defn- horogram-id
  [horogram-id-or-atom]
  #?(:clj (if (instance? clojure.lang.IAtom horogram-id-or-atom)
            (:id @horogram-id-or-atom)
            horogram-id-or-atom)
     :cljs (if (satisfies? IDeref horogram-id-or-atom)
             (:id @horogram-id-or-atom)
             horogram-id-or-atom)))

(defn set-cell-color
  "Set or clear the custom color of a single cell in a ring.

  `horogram-atom` is the state atom returned by `draw-horogram`.
  `ring-index` and `cell-index` identify the cell. `color` is an RGB vector; if
  it is nil, the transient override is removed and the cell falls back to its
  base color, or its default interval-size color if no base color is set.
  Returns the cell's note data map."
  [horogram-atom ring-index cell-index color]
  (swap! horogram-atom update :cell-colors
         (fn [cell-colors]
           (let [cell-colors (or cell-colors {})
                 ring-colors (get cell-colors ring-index {})
                 ring-colors (if color
                               (assoc ring-colors cell-index color)
                               (dissoc ring-colors cell-index))]
             (if (seq ring-colors)
               (assoc cell-colors ring-index ring-colors)
               (dissoc cell-colors ring-index)))))
  (when-let [applet (:applet (get @horograms (horogram-id horogram-atom)))]
    (request-redraw! applet))
  {:color color :index cell-index})

(defn set-base-cell-colors
  "Replace the base color scheme for the current rings.

  `base-cell-colors` is a vector of per-ring vectors of per-cell RGB colors.
  Pass nil to clear base colors. Per-cell transient overrides are preserved.
  Triggers one redraw when the horogram is registered."
  [horogram-atom base-cell-colors]
  (swap! horogram-atom assoc :base-cell-colors
         (normalize-base-cell-colors base-cell-colors))
  (when-let [applet (:applet (get @horograms (horogram-id horogram-atom)))]
    (request-redraw! applet))
  nil)

(defn set-ring-border-color
  "Set or clear the border color for one ring.

  `color` is an RGB vector, or nil to restore the default white borders.
  Triggers one redraw when the horogram is registered."
  [horogram-atom ring-index color]
  (swap! horogram-atom update :ring-border-colors
         (fn [colors]
           (let [colors (or colors {})]
             (if color
               (assoc colors ring-index color)
               (dissoc colors ring-index)))))
  (when-let [applet (:applet (get @horograms (horogram-id horogram-atom)))]
    (request-redraw! applet))
  nil)

(defn set-ring-label-outline-color
  "Set or clear the number-label outline color for one ring.

  `color` is an RGB vector, or nil to remove the outline. Triggers one redraw
  when the horogram is registered."
  [horogram-atom ring-index color]
  (swap! horogram-atom update :ring-label-outline-colors
         (fn [colors]
           (let [colors (or colors {})]
             (if color
               (assoc colors ring-index color)
               (dissoc colors ring-index)))))
  (when-let [applet (:applet (get @horograms (horogram-id horogram-atom)))]
    (request-redraw! applet))
  nil)

(defn get-base-cell-color
  "Return a cell's base color, falling back to its default interval-size color.

  This ignores transient overrides set by `set-cell-color`."
  [horogram-atom ring-index cell-index]
  (let [{:keys [rings base-cell-colors]} @horogram-atom
        ring (get rings ring-index)]
    (when ring
      (or (get-in base-cell-colors [ring-index cell-index])
          (get-in (prepare-ring ring) [:intervals-data cell-index :color])))))

(defn get-cell-color
  "Return a cell's effective color.

  Precedence is transient override, then base color, then default
  interval-size color."
  [horogram-atom ring-index cell-index]
  (let [state @horogram-atom]
    (when (get-in state [:rings ring-index])
      (or (get-in state [:cell-colors ring-index cell-index])
          (get-base-cell-color horogram-atom ring-index cell-index)))))

(defn close-horogram!
  "Close an open horogram and remove it from the registry.

  Accepts either the id used with `draw-horogram` or the state atom returned by
  it. With no argument, closes the default `::horogram` sketch. Calls the
  sketch's `:on-close` callback once when available, and is safe to call when
  the sketch is already closed."
  ([] (close-horogram! ::horogram))
  ([horogram-id-or-atom]
   (let [id (horogram-id horogram-id-or-atom)
         entry (get @horograms id)]
     (when entry
       (let [applet (:applet entry)]
         (swap! horograms dissoc id)
         (try
           (when-let [close! (:close! entry)]
             (close!))
           (finally
             (when applet
               (try
                 (q/with-sketch applet
                   (q/exit))
                 (catch #?(:clj Exception :cljs :default) _ nil)))))))
     nil)))

(defn- save-image-one-shot
  [{:keys [scale-data scales rings period width height id title background-color
           line-color line-width base-cell-colors cell-colors ring-border-colors
           ring-label-outline-colors]} path]
  (let [rings (or rings
                  (normalize-rings {:scales scales
                                    :scale-data scale-data
                                    :period period}))
        width (or width 800)
        height (or height 800)
        title (horogram-title (or id ::horogram) title)
        state {:rings rings
               :background-color (or background-color default-background-color)
               :line-color (or line-color default-line-color)
               :line-width line-width
               :base-cell-colors (normalize-base-cell-colors base-cell-colors)
               :cell-colors (or cell-colors {})
               :ring-border-colors (or ring-border-colors {})
               :ring-label-outline-colors (or ring-label-outline-colors {})}]
    #?(:clj
       (do
         (q/sketch
          :title title
          :size [width height]
          :settings (fn []
                      (q/pixel-density 2)
                      (q/smooth 8))
          :setup (fn []
                   (q/no-loop))
          :draw (fn []
                  (draw state)
                  (q/save path)
                  (q/exit)))
         path)
       :cljs
       (throw (ex-info "One-shot image rendering is only supported on the JVM."
                       {:path path})))))

(defn- find-horogram-entry
  [data-atom]
  (some (fn [[_ entry]]
          (when (identical? data-atom (:data-atom entry))
            entry))
        @horograms))

(defn- full-path
  [path]
  #?(:clj (.getAbsolutePath (java.io.File. path))
     :cljs path))

(defn- ensure-parent-dirs!
  [path]
  #?(:clj
     (when-let [parent (.getParentFile (java.io.File. path))]
       (.mkdirs parent))
     :cljs nil))

(defn save-image
  "Save a horogram image.

  `(save-image horogram-atom path)` requests a save from the open horogram
  sketch. The save is scheduled for the next draw.

  `(save-image opts path)` creates a one-shot Quil sketch from the same options
  accepted by `draw-horogram`, renders, saves, and exits. This form is supported
  only on the JVM.

  Returns the full (absolute) path on the JVM."
  [horogram-or-opts path]
  (let [path (full-path path)]
    (ensure-parent-dirs! path)
    (if (map? horogram-or-opts)
      (save-image-one-shot horogram-or-opts path)
      (let [data-atom horogram-or-opts
            entry (find-horogram-entry data-atom)]
        (if-let [applet (:applet entry)]
          (do
            (swap! data-atom assoc :save-path path)
            (request-redraw! applet)
            path)
          (save-image-one-shot @data-atom path))))))

(comment
  (require '[erv.mos.core :refer [gen->scale-data-vec]]
           '[erv.edo.core :as edo])

  (def config {:id :phi-horogram
               :period 2
               :scales (->> 2
                            (gen->scale-data-vec (rationalize 1.618))
                            (map :scale)
                            (drop 1))
               ;; left click on a cell
               :on-click (fn [{:keys [index scale-data note]}]
                           (println index scale-data note))
               ;; right click on a ring
               :on-right-click (fn [{:keys [index scale-data]}]
                                 (println index scale-data))})

  (def horogram (draw-horogram config))
  (save-image horogram "resources/horograms/phi-horogram.png")
  (save-image {:scale-data [scale-data]} "resources/horograms/phi-horogram-one-shot.png"))
