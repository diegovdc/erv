(ns erv.visualizers.lattice.v1.lattice
  (:require
   [clojure.string :as str]
   [erv.lattice.v2 :refer [base-coords ratios->lattice-data]]
   [erv.utils.exact :as exact]
   [erv.visualizers.played-notes :as played-notes]
   [quil.core :as q :include-macros true]))

(defn- normalize-ratio
  [ratio]
  #?(:clj ratio
     :cljs (if (exact/exact? ratio)
             ratio
             (exact/->exact ratio))))

(defn- ratio->display
  [ratio]
  #?(:clj (str ratio)
     :cljs (if (exact/exact? ratio)
             (exact/exact->string ratio)
             (str ratio))))

(defn- normalize-ratio-keyed-map
  [ratio->node-name]
  #?(:clj ratio->node-name
     :cljs (if (map? ratio->node-name)
             (into {}
                   (map (fn [[ratio node-name]]
                          [(normalize-ratio ratio) node-name]))
                   ratio->node-name)
             ratio->node-name)))

(def ^:private default-background-color [0 0 0])
(def ^:private default-line-color [255 255 255])
(def ^:private virtual-node-color [120 120 120])
(def ^:private edge-stroke-weight 0.2)
(def ^:private node-stroke-weight 3.5)
(def ^:private default-view-padding 8)
(def ^:private virtual-node-diameter 5)
(def ^:private virtual-node-stroke-weight edge-stroke-weight)
(def ^:private node-radius (/ node-stroke-weight 2))
(def ^:private virtual-node-radius (+ (/ virtual-node-diameter 2)
                                      (/ virtual-node-stroke-weight 2)))
(def ^:private normal-label-size 5)
(def ^:private virtual-label-size 4)
(def ^:private dotted-line-dot-length 2)
(def ^:private dotted-line-gap-length 3)

(defn- normalize-view-padding
  [padding]
  (max 0 (or padding default-view-padding)))

(defn- note-labels
  [scale]
  (reduce (fn [labels {:keys [bounded-ratio] :as note}]
            (let [ratio (normalize-ratio bounded-ratio)]
              (if (contains? labels ratio)
                labels
                (assoc labels ratio (:label note)))))
          {}
          scale))

(defn- note-configs
  [scale]
  (reduce (fn [configs {:keys [bounded-ratio] :as note}]
            (let [ratio (normalize-ratio bounded-ratio)]
              (if (contains? configs ratio)
                configs
                (assoc configs ratio (:lattice/config note)))))
          {}
          scale))

(defn- virtual-node-style?
  [node-data]
  (or (:virtual node-data)
      (= :virtual (:lattice/config node-data))))

(defn- node-color
  ([node-data]
   (node-color node-data default-line-color))
  ([node-data line-color]
   (let [config (:lattice/config node-data)]
     (or (when (map? config) (:color config))
         (if (virtual-node-style? node-data)
           virtual-node-color
           line-color)))))

(defn- virtual-coords
  [data]
  (->> data
       (filter virtual-node-style?)
       (map :coords)
       (map (juxt :x :y))
       set))

(defn- show-node-label?
  [node-data virtual-node-labels]
  (or (not (virtual-node-style? node-data))
      virtual-node-labels))

(defn- node-label-size
  [node-data]
  (if (virtual-node-style? node-data)
    virtual-label-size
    normal-label-size))

(defn- node-marker-radius
  [node-data]
  (if (virtual-node-style? node-data)
    virtual-node-radius
    node-radius))

(defn- dotted-line!
  [x1 y1 x2 y2]
  (let [dx (- x2 x1)
        dy (- y2 y1)
        length (Math/sqrt (+ (* dx dx) (* dy dy)))
        step (+ dotted-line-dot-length dotted-line-gap-length)]
    (when (pos? length)
      (doseq [start (range 0 length step)]
        (let [end (min length (+ start dotted-line-dot-length))
              t1 (/ start length)
              t2 (/ end length)]
          (q/line (+ x1 (* dx t1)) (+ y1 (* dy t1))
                  (+ x1 (* dx t2)) (+ y1 (* dy t2))))))))

(defn- set-window-title!
  [applet title]
  #?(:clj (try
            (.setTitle (.getSurface applet) title)
            (catch Exception _ nil))
     :cljs nil))

(defn- node-name
  [text-type period
   ratio->node-name ratio->label
   {:keys [denom-factors numer-factors ratio]
    :as _node-data}]
  (let [period (normalize-ratio period)
        denom-factors* (str/join "*" (remove #(= period %) denom-factors))
        override (when ratio->node-name
                   (ratio->node-name ratio))
        label (get ratio->label ratio)]
    (cond
      (some? override) (str override)
      (some? label) (str label)
      (= :factors @text-type) (str (str/join "*" (let [ns (remove #(= period %) numer-factors)]
                                                   (if (seq ns) ns [1])))
                                   (when (seq denom-factors*)
                                     (str "/" denom-factors*)))
      :else (ratio->display ratio))))

(defn- add-node-labels
  [{:keys [data text-type period ratio->node-name ratio->label ratio->config]
    :as lattice-data}]
  (let [text-type* (atom text-type)]
    (assoc lattice-data
           :data
           (mapv (fn [node-data]
                   (let [node-data (assoc node-data
                                          :label
                                          (node-name text-type* period ratio->node-name
                                                     ratio->label node-data))
                         config (get ratio->config (:ratio node-data))]
                     (cond-> node-data
                       (some? config) (assoc :lattice/config config))))
                 data))))

(defn- label-text
  [text-type period ratio->node-name ratio->label node-data]
  (or (:label node-data)
      (node-name text-type period ratio->node-name ratio->label node-data)))

(defn- node-label-widths
  [data text-type period ratio->node-name ratio->label virtual-node-labels]
  (reduce (fn [widths node-data]
            (if (show-node-label? node-data virtual-node-labels)
              (let [label (label-text text-type period ratio->node-name
                                      ratio->label node-data)]
                (q/text-size (node-label-size node-data))
                (assoc widths (:ratio node-data) (q/text-width label)))
              widths))
          {}
          data))

(defn- extend-bounds
  [{:keys [min-x max-x min-y max-y] :as bounds} data label-widths]
  (reduce (fn [{:keys [min-x max-x min-y max-y] :as bounds} node-data]
            (let [x (get-in node-data [:coords :x])
                  y (get-in node-data [:coords :y])
                  radius (node-marker-radius node-data)
                  bounds (assoc bounds
                                :min-x (min min-x (- x radius))
                                :max-x (max max-x (+ x radius))
                                :min-y (min min-y (- y radius))
                                :max-y (max max-y (+ y radius)))]
              (if-let [width (get label-widths (:ratio node-data))]
                (let [size (node-label-size node-data)]
                  (assoc bounds
                         :max-x (max (:max-x bounds) (+ x 2 width))
                         :min-y (min (:min-y bounds) (- y 0.4 size))))
                bounds)))
          bounds
          data))

(defn- view-geometry
  ([width height min-x max-x min-y max-y]
   (view-geometry width height min-x max-x min-y max-y
                  default-view-padding))
  ([width height min-x max-x min-y max-y padding]
   (let [padding (normalize-view-padding padding)
         usable-width (max 1 (- width (* 2 padding)))
         usable-height (max 1 (- height (* 2 padding)))
         x-length (inc (- max-x min-x))
         y-length (inc (- max-y min-y))]
     {:cx (/ width 2)
      :cy (/ height 2)
      :zoom (double
             (min (/ usable-width x-length)
                  (/ usable-height y-length)))})))

(defn- draw* [text-type lattice-data]
  (let [lattice-data* @lattice-data
        {:keys [data edges min-x max-x min-y max-y period played-notes
                ratio->node-name ratio->label virtual-node-labels
                view-padding background-color line-color]}
        lattice-data*
        background-color (or background-color default-background-color)
        line-color (or line-color default-line-color)
        text-type* @text-type
        label-widths (node-label-widths data text-type* period ratio->node-name
                                        ratio->label virtual-node-labels)
        content-bounds (extend-bounds
                        {:min-x min-x :max-x max-x
                         :min-y min-y :max-y max-y}
                        data label-widths)
        {:keys [min-x max-x min-y max-y]} content-bounds
        {:keys [cx cy zoom]}
        (view-geometry (q/width) (q/height) min-x max-x min-y max-y
                       view-padding)
        virtual-coord-set (virtual-coords data)]
    (apply q/background background-color)
    (q/translate cx cy)
    (q/scale zoom)

    (apply q/stroke line-color)

    (apply q/fill line-color)
    #_(q/push-matrix)
    (q/translate (- (/ (+ max-x min-x) 2))
                 (- (/ (+ max-y min-y) 2)))

    (apply q/fill line-color)
    (q/stroke-weight edge-stroke-weight)
    (doseq [edge edges]
      (let [[coords-1 coords-2] edge
            virtual? (or (contains? virtual-coord-set
                                    [(:x coords-1) (:y coords-1)])
                         (contains? virtual-coord-set
                                    [(:x coords-2) (:y coords-2)]))]
        (q/stroke (if virtual? virtual-node-color line-color))
        (if virtual?
          (dotted-line! (:x coords-1) (:y coords-1)
                        (:x coords-2) (:y coords-2))
          (q/line (:x coords-1)
                  (:y coords-1)
                  (:x coords-2)
                  (:y coords-2)))))
    (q/stroke-weight node-stroke-weight)
    (doseq [{:keys [coords] :as node-data} data]
      (if (virtual-node-style? node-data)
        (do
          (q/no-fill)
          (q/stroke-weight virtual-node-stroke-weight)
          (apply q/stroke (node-color node-data line-color))
          (q/ellipse (:x coords) (:y coords)
                     virtual-node-diameter virtual-node-diameter))
        (do
          (q/fill (node-color node-data line-color))
          (q/stroke-weight node-stroke-weight)
          (apply q/stroke (node-color node-data line-color))
          (q/point (:x coords) (:y coords))))
      (q/stroke-weight node-stroke-weight)
      (apply q/stroke line-color))
    (doseq [{:keys [coords ratio] :as node-data} data]
      (when (and (not (:virtual node-data))
                 (not-empty (get played-notes ratio)))
        (doseq [{:keys [index color stroke-weight]
                 :or {color [170 0 80]
                      stroke-weight 3.5}}
                (if (vector? (get played-notes ratio))
                  (rseq (get played-notes ratio))
                  (reverse (get played-notes ratio)))]
          (q/stroke-weight (+ stroke-weight (* index 2)))
          (apply q/stroke color)
          (q/point (:x coords) (:y coords)))))
    (q/stroke-weight node-stroke-weight)
    (apply q/stroke line-color)
    (q/stroke-weight 0)
    #_(q/fill 255 0 0)
    (doseq [{:keys [coords] :as node-data} data]
      (when (show-node-label? node-data virtual-node-labels)
        (q/text-size (node-label-size node-data))
        (q/fill (if (virtual-node-style? node-data)
                  virtual-node-color
                  line-color))
        (q/text (label-text text-type* period ratio->node-name ratio->label
                            node-data)
                (+ (:x coords) 2) (- (:y coords) 0.4))))))

(defn- draw [text-type lattice-data]
  (fn [] (draw* text-type lattice-data)))

(defonce ^:private lattices (atom {}))

(defn draw-lattice
  [{:keys [id
           scale-data
           ratios
           coords
           period
           width
           height
           text-type
           ratio->node-name ;; a map of ratios to string, or a function
           virtual-nodes
           virtual-node-labels
           view-padding
           background-color
           line-color
           custom-edges ;; a set of ratios that should also be connected, i.e. #{17/7}
           on-close
           frame-rate
           host]
    :or {width 1300
         height 800
         on-close (fn [])
         text-type :ratios ;; #{:factors :ratios}
         virtual-nodes true
         virtual-node-labels true
         view-padding default-view-padding
         background-color default-background-color
         line-color default-line-color
         frame-rate 24
         host "lattice-canvas"}}]
  (let [ratios (->> (if scale-data
                      (->> scale-data :scale (map :bounded-ratio))
                      ratios)
                    (mapv normalize-ratio))
        custom-edges (->> (or custom-edges (-> scale-data :meta :lattice/custom-edges) #{})
                          (map normalize-ratio)
                          set)
        period (normalize-ratio (or period (-> scale-data :meta :period) 2))
        ratio->node-name (normalize-ratio-keyed-map ratio->node-name)
        ratio->label (note-labels (or (:scale scale-data) []))
        ratio->config (note-configs (or (:scale scale-data) []))
        coords (or coords (-> scale-data :meta :lattice/coords) base-coords)
        scl-name (-> scale-data :meta :scl/name)
        title (if scl-name
                (str scl-name " (" id ")")
                (str "(" id ")"))
        existing-lattice (get @lattices id)
        closed? (atom false)
        close! (fn []
                 (when (compare-and-set! closed? false true)
                   (when id (swap! lattices dissoc id))
                   (on-close)))
        lattice-data* (-> (ratios->lattice-data coords
                                                ratios
                                                {:custom-edges custom-edges
                                                 :period period
                                                 :virtual-nodes virtual-nodes})
                          (assoc :custom-edges custom-edges
                                 :period period
                                 :coords coords
                                 :played-notes {}
                                 :ratio->node-name ratio->node-name
                                 :ratio->label ratio->label
                                 :ratio->config ratio->config
                                 :virtual-nodes virtual-nodes
                                 :virtual-node-labels virtual-node-labels
                                 :view-padding (normalize-view-padding view-padding)
                                 :background-color (or background-color
                                                       default-background-color)
                                 :line-color (or line-color default-line-color)
                                 :text-type text-type)
                          add-node-labels)
        lattice-data (if existing-lattice
                       (do (reset! (:data-atom existing-lattice) lattice-data*)
                           (:data-atom existing-lattice))
                       (atom lattice-data*))
        text-type* (atom text-type)
        applet (if existing-lattice
                 (:applet existing-lattice)
                 (q/sketch
                  :title title
                  :host host
                  :size [width height]
                  :features [:resizable]
                  :settings (fn []
                              (q/smooth 80))
                  :setup (fn []
                           #_(q/pixel-density 2)
                           (q/frame-rate frame-rate)
                           #?(:clj (q/text-font (q/create-font "Monospace" 5) 5)))
                  :draw (fn []
                          (draw* text-type* lattice-data))
                  :on-close close!))]
    (when-not applet
      (throw (ex-info "Could not create lattice sketch. In ClojureScript, :host is required."
                      {:id id :host host})))
    (when existing-lattice
      (set-window-title! applet title))
    (when id
      (swap! lattices assoc id {:data-atom lattice-data
                                :applet applet
                                :close! (or (:close! existing-lattice) close!)}))
    lattice-data))

(defn close-lattice!
  "Close an open lattice and remove it from the registry.

  Accepts the id used with `draw-lattice`. Calls the sketch's `:on-close`
  callback once when available, and is safe to call when the sketch is already
  closed."
  [id]
  (let [entry (get @lattices id)]
    (when entry
      (let [applet (:applet entry)]
        (swap! lattices dissoc id)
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
  "Add a highlight record to a lattice state atom."
  [lattice-atom ratio-data]
  (played-notes/add-played-ratio lattice-atom ratio-data))

(defn remove-played-ratio
  "Remove a highlight record from a lattice state atom."
  [lattice-atom ratio-data]
  (played-notes/remove-played-ratio lattice-atom ratio-data))

(defn remove-all-played-ratios
  "Remove every highlight record from a lattice state atom."
  [lattice-atom]
  (played-notes/remove-all-played-ratios lattice-atom))

(defn set-view-padding!
  "Set the fixed screen-pixel padding used by the lattice layout.

  Pass nil to restore the default (8 pixels)."
  [lattice-atom padding]
  (swap! lattice-atom assoc :view-padding
         (normalize-view-padding padding))
  nil)

(defn update-ratios!
  [lattice-atom new-ratios]
  (swap! lattice-atom
         (fn [{:keys [custom-edges period coords virtual-nodes] :as lattice-data}]
           (-> (merge lattice-data
                      (ratios->lattice-data (or coords base-coords)
                                            (mapv normalize-ratio new-ratios)
                                            {:custom-edges custom-edges
                                             :period period
                                             :virtual-nodes virtual-nodes}))
               add-node-labels))))
