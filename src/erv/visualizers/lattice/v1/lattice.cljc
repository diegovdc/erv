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

(defn- set-window-title!
  [applet title]
  #?(:clj (try
            (.setTitle (.getSurface applet) title)
            (catch Exception _ nil))
     :cljs nil))

(defn- node-name
  [text-type period
   ratio->node-name
   {:keys [denom-factors numer-factors ratio]
    :as _node-data}]
  (let [period (normalize-ratio period)
        denom-factors* (str/join "*" (remove #(= period %) denom-factors))]
    (cond
      ratio->node-name (str (ratio->node-name ratio))
      (= :factors @text-type) (str (str/join "*" (let [ns (remove #(= period %) numer-factors)]
                                                   (if (seq ns) ns [1])))
                                   (when (seq denom-factors*)
                                     (str "/" denom-factors*)))
      :else (ratio->display ratio))))

(defn- add-node-labels
  [{:keys [data text-type period ratio->node-name] :as lattice-data}]
  (let [text-type* (atom text-type)]
    (assoc lattice-data
           :data
           (mapv (fn [node-data]
                   (assoc node-data
                          :label
                          (node-name text-type* period ratio->node-name node-data)))
                 data))))

(defn- view-geometry
  [width height min-x max-x min-y max-y]
  (let [x-length (->> [min-x max-x]
                      (map #(Math/abs %))
                      (apply + 1)) ;; prevent div by zero below
        y-length (->> [min-y max-y]
                      (map #(Math/abs %))
                      (apply + 1))] ;; prevent div by zero below
    {:cx (/ width 2)
     :cy (/ height 2)
     :zoom (* 0.7 (min (/ width x-length)
                       (/ height y-length)))}))

(defn- draw* [text-type lattice-data]
  (let [lattice-data* @lattice-data
        {:keys [data edges min-x max-x min-y max-y period played-notes ratio->node-name]}
        lattice-data*
        {:keys [cx cy zoom]}
        (view-geometry (q/width) (q/height) min-x max-x min-y max-y)
        text-type* @text-type]
    (q/background 0)
    (q/translate cx cy)
    (q/scale zoom)

    (q/stroke 255 255)

    (q/fill 255 255)
    #_(q/push-matrix)
    (q/translate (- (/ (+ max-x min-x) 2))
                 (- (/ (+ max-y min-y) 2)))

    (q/fill 255)
    (q/stroke-weight 0.2)
    (doseq [edge edges]
      (let [[coords-1 coords-2] edge]
        (q/line (:x coords-1)
                (:y coords-1)
                (:x coords-2)
                (:y coords-2))))
    (q/stroke-weight 3.5)
    (doseq [{:keys [coords ratio]} data]
      (when-let [notes (not-empty (played-notes ratio))]
        (doseq [{:keys [index color stroke-weight]
                 :or {color [170 0 80]
                      stroke-weight 3.5}}
                (if (vector? notes) (rseq notes) (reverse notes))]
          (q/stroke-weight (+ stroke-weight (* index 2)))
          (apply q/stroke color)
          (q/point (:x coords) (:y coords))))
      (q/point (:x coords) (:y coords))
      (q/stroke-weight 3.5)
      (q/stroke 255 255))
    (q/text-size 5)
    (q/stroke-weight 0)
    #_(q/fill 255 0 0)
    (doseq [{:keys [coords] :as node-data} data]
      (q/text (or (:label node-data)
                  (node-name text-type* period ratio->node-name node-data))
              (+ (:x coords) 2) (- (:y coords) 0.4)))))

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
           custom-edges ;; a set of ratios that should also be connected, i.e. #{17/7}
           on-close
           frame-rate
           host]
    :or {width 1300
         height 800
         on-close (fn [])
         text-type :ratios ;; #{:factors :ratios}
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
                                                 :period period})
                          (assoc :custom-edges custom-edges
                                 :period period
                                 :coords coords
                                 :played-notes {}
                                 :ratio->node-name ratio->node-name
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

(defn update-ratios!
  [lattice-atom new-ratios]
  (swap! lattice-atom
         (fn [{:keys [custom-edges period coords] :as lattice-data}]
           (-> (merge lattice-data
                      (ratios->lattice-data (or coords base-coords)
                                            (mapv normalize-ratio new-ratios)
                                            {:custom-edges custom-edges
                                             :period period}))
               add-node-labels))))
