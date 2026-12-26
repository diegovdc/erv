(ns erv.visualizers.pitch-wheel.v1.pitch-wheel
  (:require
   [erv.visualizers.played-notes :as played-notes]
   [erv.visualizers.pitch-wheel.v1.state :as state]
   [quil.core :as q :include-macros true]))

(def ^:private width 600)
(def ^:private height 600)
(def ^:private node-size 10)
(def ^:private ratio-label-offset 20)
(def ^:private cents-label-offset 24)
(def ^:private reference-radius 240)
(def ^:private virtual-line-color [120 120 120])
(def ^:private virtual-line-stroke-weight 1.5)
(def ^:private virtual-line-dash-length 8)
(def ^:private virtual-line-gap-length 6)

(defn- setup [frame-rate]
  (q/frame-rate frame-rate))

(defn- set-window-title!
  [applet title]
  #?(:clj (try
            (.setTitle (.getSurface applet) title)
            (catch Exception _ nil))
     :cljs nil))

(defn- readable-tangent-angle
  [angle]
  (let [tangent (+ angle (/ Math/PI 2))]
    (if (and (> tangent (/ Math/PI 2))
             (< tangent (* 1.5 Math/PI)))
      (- tangent Math/PI)
      tangent)))

(defn- draw-label
  [text radius angle]
  (q/push-matrix)
  (q/rotate angle)
  (q/translate radius 0)
  (q/rotate (- (readable-tangent-angle angle) angle))
  (q/text text 0 0)
  (q/pop-matrix))

(defn- dashed-line!
  [length]
  (let [step (+ virtual-line-dash-length virtual-line-gap-length)]
    (doseq [start (range 0 length step)]
      (q/line start 0
              (min length (+ start virtual-line-dash-length)) 0))))

(defn- wheel-geometry
  [width height]
  (let [diam (* 0.8 (min width height))
        radius (/ diam 2)]
    {:cx (/ width 2)
     :cy (/ height 2)
     :diam diam
     :radius radius
     :scale (/ radius reference-radius)}))

(defn- draw*
  [state]
  (let [{:keys [scale+added-notes arcs max-arcs analyze-cs? note-angles
                note-labels interval-labels interval-angles played-notes
                label-size virtual-line-angles background-color line-color]}
        @state
        background-color (or background-color state/default-background-color)
        line-color (or line-color state/default-line-color)
        {:keys [cx cy diam radius scale]}
        (wheel-geometry (q/width) (q/height))
        node-diameter (* node-size scale)
        ratio-offset (* ratio-label-offset scale)
        cents-offset (* cents-label-offset scale)
        arc-base (* 140 scale)
        arc-step (* 10 scale)]
    (apply q/background background-color)
    (q/translate cx cy)
    (apply q/stroke line-color)

    (q/no-fill)
    (q/stroke-weight 4)
    (q/stroke 0 100 0 170)

    (q/stroke virtual-line-color)
    (q/stroke-weight virtual-line-stroke-weight)
    (doseq [angle virtual-line-angles]
      (q/push-matrix)
      (q/rotate angle)
      (dashed-line! radius)
      (q/pop-matrix))

    (apply q/stroke line-color)
    (q/stroke-weight 4)
    (doseq [[angle {:keys [color]}] (map vector note-angles scale+added-notes)]
      (q/push-matrix)
      (q/rotate angle)
      (if color
        (apply q/stroke color)
        (apply q/stroke line-color))
      (q/line 0 0 radius 0)
      (q/pop-matrix))

    (apply q/stroke line-color)

    ;; Draw a circle at x y with the correct diameter.
    (q/ellipse 0 0 diam diam)

    (when analyze-cs?
      (doseq [[i {:keys [start end]}] (take max-arcs (map-indexed vector arcs))]
        (q/stroke 255 0 0)
        (let [arc-radius (+ arc-base (* i arc-step))]
          (q/arc 0 0 arc-radius arc-radius start end))))

    (q/no-stroke)
    (doseq [[angle {:keys [color]}]
            (map vector note-angles scale+added-notes)]
      (q/push-matrix)
      (q/rotate angle)
      (if color
        (apply q/fill color)
        (apply q/fill line-color))
      (q/ellipse radius 0 node-diameter node-diameter)
      (q/pop-matrix))

    (doseq [[angle {:keys [bounded-ratio]}]
            (map vector note-angles scale+added-notes)]
      (when-let [notes (not-empty (get played-notes bounded-ratio))]
        (doseq [{:keys [index color stroke-weight]
                 :or {color [170 0 80]
                      stroke-weight 3.5}}
                (if (vector? notes) (rseq notes) (reverse notes))]
          (q/push-matrix)
          (q/rotate angle)
          (apply q/fill color)
          (let [diameter (+ node-diameter (* 2 stroke-weight) (* 2 index))]
            (q/ellipse radius 0 diameter diameter))
          (q/pop-matrix))))

    (apply q/fill line-color)
    (q/text-align :center :center)
    (q/text-size label-size)
    (doseq [[label angle] (map vector note-labels note-angles)]
      (draw-label label (+ radius ratio-offset) angle))
    (doseq [[label angle] (map vector interval-labels interval-angles)]
      (draw-label label (- radius cents-offset) angle))))

(defn- draw
  [state]
  (fn []
    (draw* state)))

(defonce ^:private pitch-wheels (atom {}))

(defn draw!
  "Create or reuse a pitch-wheel sketch and return its state atom.

  Options:
    :id          registry key
    :scale-data  scale-data map with :scale and optional :meta
    :ratios      vector of ratios, converted with `ratios->scale`
    :period      period override; defaults to metadata or 2
    :added-notes vector of note maps, usually with :bounded-ratio and :color
    :virtual-lines vector of scale-like note maps (:bounded-ratio and
                 :bounding-period), drawn as dashed guide lines; they do not
                 participate in labels, intervals, arcs, or highlighting
    :background-color RGB vector (default [0 0 0])
    :line-color  RGB vector for default lines, markers, and labels
                 (default [255 255 255])
    :analyze-cs? when true, compute and draw non-constant-structure arcs
    :text-type   :ratios (default) or :cents for the note-line labels
    :label-size  size for note-line and interval labels (default 16)
    :frame-rate  draw rate in frames per second (default 24)
    :on-close    callback invoked after the sketch closes or
                 `close-pitch-wheel!` is called
    :host        ClojureScript canvas host element or id

  Reusing an `:id` updates the existing sketch. Current highlights,
  `:text-type`, `:label-size`, `:background-color`, and `:line-color` are
  preserved unless the display options are supplied in the new config."
  [{:keys [id scale-data on-close host frame-rate]
    :or {on-close (fn [])
         host "pitch-wheel"
         frame-rate 24}
    :as config}]
  (let [existing-pitchwheel (get @pitch-wheels id)
        previous (some-> existing-pitchwheel :data-atom deref)
        config (cond-> config
                 (and previous (not (contains? config :text-type)))
                 (assoc :text-type (:text-type previous))

                 (and previous (not (contains? config :label-size)))
                 (assoc :label-size (:label-size previous))

                 (and previous (not (contains? config :background-color)))
                 (assoc :background-color (:background-color previous))

                 (and previous (not (contains? config :line-color)))
                 (assoc :line-color (:line-color previous)))
        scl-name (-> scale-data :meta :scl/name)
        title (if scl-name
                (str scl-name " (" id ")")
                (str "(" id ")"))
        closed? (atom false)
        close! (fn []
                 (when (compare-and-set! closed? false true)
                   (when id (swap! pitch-wheels dissoc id))
                   (on-close)))
        data* (cond-> (state/make-state config)
                previous (assoc :played-notes (:played-notes previous)))
        state (if existing-pitchwheel
                (do (reset! (:data-atom existing-pitchwheel) data*)
                    (:data-atom existing-pitchwheel))
                (atom data*))
        applet (if existing-pitchwheel
                 (:applet existing-pitchwheel)
                 (q/sketch
                  :title title
                  :host host
                  :settings #(q/smooth 80)
                  :setup #(setup frame-rate)
                  :draw (draw state)
                  :size [width height]
                  :features [:resizable]
                  :on-close close!))]
    (when-not applet
      (throw (ex-info "Could not create pitch-wheel sketch. In ClojureScript, :host is required."
                      {:id id :host host})))
    (when existing-pitchwheel
      (set-window-title! applet title))
    (when id
      (swap! pitch-wheels assoc id {:data-atom state
                                    :applet applet
                                    :close! (or (:close! existing-pitchwheel) close!)}))
    state))

(defn close-pitch-wheel!
  "Close an open pitch-wheel sketch and remove it from the registry.

  Accepts the id used with `draw!`. Calls the sketch's `:on-close` callback
  once when available, and is safe to call when the sketch is already closed."
  [id]
  (let [entry (get @pitch-wheels id)]
    (when entry
      (let [applet (:applet entry)]
        (swap! pitch-wheels dissoc id)
        (try
          (when-let [close! (:close! entry)]
            (close!))
          (finally
            (when applet
              (try
                (q/with-sketch applet
                  (q/exit))
                (catch #?(:clj Exception :cljs :default) _ nil)))))))
    nil))

(defn add-played-ratio
  "Add a highlight record to a pitch-wheel state atom."
  [state-atom ratio-data]
  (played-notes/add-played-ratio state-atom ratio-data))

(defn remove-played-ratio
  "Remove a highlight record from a pitch-wheel state atom."
  [state-atom ratio-data]
  (played-notes/remove-played-ratio state-atom ratio-data))

(defn remove-all-played-ratios
  "Remove every highlight record from a pitch-wheel state atom."
  [state-atom]
  (played-notes/remove-all-played-ratios state-atom))
