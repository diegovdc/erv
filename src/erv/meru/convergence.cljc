(ns erv.meru.convergence
  (:require [clojure.string :as str]
            [erv.meru.recurrent-series :as meru.rs]
            [erv.utils.complex :refer [->Complex c-abs c-add c-div c-mul c-pow
                                       c-sub]]))

;; --- 2. EVALUACIÓN DE POLINOMIOS Y DURAND-KERNER ---
(defn eval-poly [coeffs x]
  (reduce (fn [acc c] (c-add (c-mul acc x) (->Complex c 0.0)))
          (->Complex 0 0) coeffs))

(defn remove-at [coll idx]
  (concat (take idx coll) (drop (inc idx) coll)))

(defn find-roots [coeffs & {:keys [iterations] :or {iterations 300}}]
  (let [n (dec (count coeffs))
        initial-roots (map (fn [k]
                             (let [base (->Complex 0.4 0.9)]
                               (reduce c-mul (->Complex 1 0) (repeat k base))))
                           (range n))]
    (loop [roots initial-roots, i 0]
      (if (>= i iterations)
        roots
        (let [new-roots
              (map-indexed
               (fn [idx z_i]
                 (let [p_zi (eval-poly coeffs z_i)
                       denom (reduce c-mul (->Complex 1 0)
                                     (map (fn [z_j] (c-sub z_i z_j))
                                          (remove-at roots idx)))]
                   (if (< (c-abs denom) 1e-12) z_i
                       (c-sub z_i (c-div p_zi denom)))))
               roots)]
          (recur new-roots (inc i)))))))

    ;; --- 3. DERIVACIÓN DEL POLINOMIO (CORREGIDA) ---
(defn recurrence->polynomial [lag-coeff-map]
  (let [max-lag (apply max (keys lag-coeff-map))
        initial-vector (vec (concat [1.0] (repeat max-lag 0.0)))]
    (reduce-kv
     (fn [coeffs lag coeff] (update coeffs lag - coeff))
     initial-vector
     lag-coeff-map)))

    ;; --- 4. LA FUNCIÓN DE PREDICCIÓN ---
(defn classify-convergence
  "Dada una recurrencia H_n = sum(c * H_{n-lag}), predice su comportamiento."
  [lag-coeff-map & {:keys [tolerance] :or {tolerance 1e-6}}]
  (let [coeffs (recurrence->polynomial lag-coeff-map)
        roots (find-roots coeffs)
        roots-with-mag (map (fn [r] {:root r :mag (c-abs r)}) roots)

            ;; Raíz dominante Forward (la de mayor magnitud)
        max-root (apply max-key :mag roots-with-mag)

            ;; Raíz dominante Backward (la de menor magnitud no-cero)
        min-root (apply min-key :mag (filter #(> (:mag %) tolerance) roots-with-mag))

            ;; Análisis Forward
        fwd-real? (< (abs (:im (:root max-root))) tolerance)
        fwd-pos? (pos? (:re (:root max-root)))
        fwd-converges? (and fwd-real? fwd-pos?)

            ;; Análisis Backward
        bwd-real? (< (abs (:im (:root min-root))) tolerance)
        bwd-pos? (pos? (:re (:root min-root)))
        bwd-converges? (and bwd-real? bwd-pos?)]

    {:forward {:converges? fwd-converges?
               :dominant-value (if fwd-real? (:re (:root max-root)) nil)
               :oscillates? (not fwd-real?)}
     :backward {:converges? bwd-converges?
                :dominant-value (if bwd-real? (/ 1.0 (:re (:root min-root))) nil)
                :oscillates? (not bwd-real?)}}))

(defn get-convergence
  [lag-coeff-map & {:keys [_tolerance] :as opts}]
  (->> (classify-convergence lag-coeff-map opts)
       vals
       (filter :converges?)
       first
       :dominant-value))
(comment

  ;; --- 5. EJEMPLOS DE USO ---

  ;; Ejemplo 1: Fibonacci (H_n = H_n-1 + H_n-2)
  ;; Debería converger hacia adelante (1.618) y oscilar hacia atrás (raíz negativa -0.618)
  (classify-convergence {1 1.0, 2 1.0})
  (get-convergence {1 1.0, 2 1.0})
  ;; => {:forward {:converges? true, :dominant-value 1.618033..., :oscillates? false}
  ;;     :backward {:converges? false, :oscillates? false} ...} 
  ;; (Nota: backward tiene una raíz negativa, por lo que no "converge" a un valor positivo estable)

  ;; Ejemplo 2: Wilson (H_n = 2H_n-3 + H_n-1)
  ;; Debería converger hacia adelante (1.695) y oscilar hacia atrás (raíces complejas)
  (classify-convergence {3 2.0, 1 1.0})

  ;; Ejemplo 3: Wilson (H_n = 4H_n-3 - 2H_n-2)
  ;; Debería divergir/oscular hacia adelante (raíces complejas dominantes) 
  ;; y converger hacia atrás (raíz real pequeña 1.1795)
  (classify-convergence {3 4.0, 2 -2.0}))

;; ---------- Solver lineal complejo (eliminación gaussiana) ----------
(defn solve-complex-system [A b]
  (let [n (count A)
        aug (mapv (fn [row val] (conj row val)) A b)]
    (loop [mat aug, col 0]
      (if (>= col n)
        (loop [sol (vec (repeat n (->Complex 0 0))), row (dec n)]
          (if (< row 0)
            sol
            (let [sum (reduce c-add (->Complex 0 0)
                              (map-indexed (fn [i v] (c-mul v (nth sol i)))
                                           (subvec (nth mat row) 0 row)))
                  val (c-div (c-sub (nth (nth mat row) n) sum)
                             (nth (nth mat row) row))]
              (recur (assoc sol row val) (dec row)))))
        (let [pivot-row (apply max-key #(c-abs (nth (nth mat %) col)) (range col n))
              mat (if (= pivot-row col) mat
                      (assoc mat col (nth mat pivot-row) pivot-row (nth mat col)))
              pv (nth (nth mat col) col)
              mat (if (< (c-abs pv) 1e-12) mat
                      (reduce (fn [m r]
                                (let [f (c-div (nth (nth m r) col) pv)]
                                  (assoc m r (mapv #(c-sub %1 (c-mul f %2))
                                                   (nth m r) (nth m col)))))
                              mat (range (inc col) n)))]
          (recur mat (inc col)))))))

(defn roots->constants [roots seeds]
  (let [k (count roots)
        A (mapv (fn [n] (mapv #(c-pow % n) roots)) (range k))
        b (mapv (fn [s] (->Complex s 0.0)) seeds)]
    (solve-complex-system A b)))

;; ============================================================
;; 4. Orden canónico: magnitud descendente, desempate por parte imaginaria
;; ============================================================
(defn sort-roots-canonical [roots constants]
  (let [paired (mapv vector roots constants)
        sorted (sort-by (fn [[r _]] [(- (c-abs r)) (- (:im r))]) paired)]
    {:roots (mapv first sorted)
     :constants (mapv second sorted)}))

;; ============================================================
;; 5. Conversión a cents
;; ============================================================
(def ^:const CENTS-COEFF (* 1200 (/ 1 (Math/log 2.0))))  ; ≈ 1731.234
(def ^:const AUDIBLE-THRESHOLD 0.003)  ; ρ por debajo de esto → inaudible

(defn cents [ratio]
  (* 1200 (/ (Math/log (double ratio)) (Math/log 2.0))))

;; ============================================================
;; 6. Análisis principal
;; ============================================================
(defn analyze-sequence-contributions
  [lag-coeff-map sequence & {:keys [threshold rho-linear-limit]
                             :or {threshold AUDIBLE-THRESHOLD
                                  rho-linear-limit 0.1}}]
  (let [coeffs (recurrence->polynomial lag-coeff-map)
        raw-roots (find-roots coeffs)
        k (count raw-roots)
        seeds (take k sequence)
        raw-constants (roots->constants raw-roots seeds)
        {:keys [roots constants]} (sort-roots-canonical raw-roots raw-constants)
        dominant (first roots)
        dominant-c (first constants)
        dominant-mag (c-abs dominant)
        pure-cents (cents dominant-mag)
        ratios   (mapv #(c-div % dominant) roots)
        c-ratios (mapv #(c-div % dominant-c) constants)
        rel-terms (fn [n] (mapv (fn [r cr] (c-mul cr (c-pow r n))) ratios c-ratios))
        sum-all   (fn [t] (reduce c-add (->Complex 0.0 0.0) t))
        cents-ratio (fn [s1 s2]
                      (when (and s1 s2
                                 (pos? (c-abs s1))
                                 (pos? (c-abs s2)))
                        (cents (* dominant-mag (/ (c-abs s1) (c-abs s2))))))]
    (map-indexed
     (fn [n H-n]
       (let [ts      (rel-terms n)
             ts-prev (when (pos? n) (rel-terms (dec n)))
             mags    (mapv c-abs ts)       ;; mags[0] = 1 exactamente
             rhos    mags                  ;; relativo al dominante

             dev-contribs
             (mapv (fn [i]
                     (if (zero? i)
                       0.0                       ;; FIX: dominante = 0.0 siempre
                       (when (and (>= n 1) (< (nth rhos i) rho-linear-limit))
                         (let [ratio  (nth ratios i)
                               decay  (c-pow ratio (dec n))
                               factor (c-sub ratio (->Complex 1 0))
                               contribution (c-mul (nth c-ratios i)
                                                   (c-mul decay factor))]
                           (* CENTS-COEFF (:re contribution))))))
                   (range k))

             s-all    (sum-all ts)
             s-prev   (when ts-prev (sum-all ts-prev))
             interval-cents     (cents-ratio s-all s-prev)
             abs-interval-cents (when interval-cents (Math/abs (double interval-cents)))
             deviation-cents    (when interval-cents (- interval-cents pure-cents))

             non-dom-rhos (rest rhos)
             max-rho      (if (seq non-dom-rhos) (apply max non-dom-rhos) 0.0)
             linear-valid? (< max-rho rho-linear-limit)]
         {:n n
          :H_n H-n
          :interval-cents interval-cents
          :abs-interval-cents abs-interval-cents
          :pure-cents pure-cents
          :deviation-cents deviation-cents
          :linear-approx-valid? linear-valid?
          :valid? linear-valid?               ;; alias para extract-series
          :max-non-dominant-rho max-rho
          :wobble-audible? (> max-rho threshold)
          :root-contribs dev-contribs
          :roots
          (mapv (fn [i]
                  (let [r (nth roots i) rho (nth rhos i)]
                    {:index i
                     :root {:re (:re r) :im (:im r)}
                     :magnitude (nth mags i)
                     :relative-to-dominant rho
                     :rho-bound-cents (* CENTS-COEFF rho)
                     :deviation-contribution-cents (nth dev-contribs i)
                     :audible? (> rho threshold)}))
                (range k))}))
     sequence)))

(defn summarise
  "Tabla resumen del análisis. Cada fila:
   - :n                índice
   - :deviation-cents  desviación real del intervalo respecto al generador puro
                       (cents, redondeada; nil si el ratio no es positivo)
   - :root-contribs    vector con la contribución de cada raíz (cents, redondeada),
                       en orden canónico: índice 0 = dominante (siempre 0.0),
                       índices 1..k-1 = no dominantes. nil cuando la aproximación
                       lineal no es válida para esa raíz (ρ > rho-linear-limit).
   - :valid?           true si la aproximación lineal es fiable en este paso

   Opciones:
     :decimals  decimales a conservar al redondear (default 2). Reduce si quieres
                una tabla más compacta; aumenta si necesitas más resolución."
  [analysis & {:keys [decimals] :or {decimals 2}}]
  (let [factor (Math/pow 10.0 decimals)
        round-to (fn [v]
                   (when (number? v)
                     (/ (Math/round (* (double v) factor)) factor)))]
    (mapv (fn [{:keys [n H_n deviation-cents linear-approx-valid? roots]}]
            {:n n
             :H_n H_n
             :deviation-cents (round-to deviation-cents)
             :root-contribs (mapv #(round-to (:deviation-contribution-cents %)) roots)
             :valid? linear-approx-valid?})
          analysis)))

(defn exact-root-contributions
  [lag-coeff-map sequence]
  (let [coeffs (recurrence->polynomial lag-coeff-map)
        raw-roots (find-roots coeffs)
        k (count raw-roots)
        seeds (take k sequence)
        raw-constants (roots->constants raw-roots seeds)
        {:keys [roots constants]} (sort-roots-canonical raw-roots raw-constants)
        dominant (first roots)
        dominant-c (first constants)
        dominant-mag (c-abs dominant)
        pure-cents (cents dominant-mag)
        ratios   (mapv #(c-div % dominant) roots)         ;; λ_i / λ_1
        c-ratios (mapv #(c-div % dominant-c) constants)   ;; c_i / c_1
        rel-terms (fn [n]
                    (mapv (fn [r cr] (c-mul cr (c-pow r n))) ratios c-ratios))
        sum-all   (fn [ts] (reduce c-add (->Complex 0.0 0.0) ts))
        cents-ratio (fn [s1 s2]
                      (when (and s1 s2
                                 (pos? (c-abs s1))
                                 (pos? (c-abs s2)))
                        (cents (* dominant-mag (/ (c-abs s1) (c-abs s2))))))]
    (map-indexed
     (fn [n H-n]
       (let [ts        (rel-terms n)
             ts-prev   (when (pos? n) (rel-terms (dec n)))
             s-all     (sum-all ts)
             s-all-p   (when ts-prev (sum-all ts-prev))
             tot-cents (cents-ratio s-all s-all-p)
             contribs  (mapv (fn [i]
                               (if (zero? i)
                                 0.0   ;; FIX: dominante → 0.0 por convención
                                 (when s-all-p
                                   (let [ts-wo  (assoc ts i (->Complex 0.0 0.0))
                                         tsp-wo (assoc ts-prev i (->Complex 0.0 0.0))
                                         c-wo   (cents-ratio (sum-all ts-wo)
                                                             (sum-all tsp-wo))]
                                     (when (and tot-cents c-wo)
                                       (- tot-cents c-wo))))))
                             (range k))
             mags      (mapv c-abs ts)        ;; mags[0] = 1 exactamente
             ;; FIX: rhos = mags, ya que mags[0] = 1 (relativo a dominante = magnitud)
             rhos      mags]
         {:n n :H_n H-n
          :interval-cents tot-cents
          :abs-interval-cents (when tot-cents (Math/abs (double tot-cents)))
          :pure-cents pure-cents
          :deviation-cents (when tot-cents (- tot-cents pure-cents))
          :valid? true
          :root-contribs contribs
          :roots (mapv (fn [i]
                         {:index i
                          :deviation-contribution-cents (nth contribs i)
                          :relative-to-dominant (nth rhos i)
                          :audible? (> (nth rhos i) 0.003)})
                       (range k))}))
     sequence)))

(comment
  (require '[erv.meru.recurrent-series :as meru.rs]
           '[erv.utils.core :refer [round2]])
  (let [params {2 1.0, 3 1.0}
        seed (->> params keys (apply max) (#(repeat % 1)))
        seed [2 -1 1]
        series (->>  (meru.rs/gen-recurrent-series {:params params
                                                    :seed seed})
                     (take 25))]
    (interleave series (map (comp (fn [xs] (map #(round2 3 %) xs)) :proportions)))

    (map #(select-keys % [:H_n :root-contribs] (summarise (analyze-sequence-contributions params series))))))

(require '[quil.core :as q]
         '[quil.middleware :as m])

;; Registro global para mantener las ventanas abiertas
(defonce open-plots (atom {}))

;; ---------- Extracción de series ----------
(defn extract-series
  [analysis & {:keys [metric] :or {metric :cents}}]
  (let [analysis (if (map? analysis) [analysis] analysis)
        first-step (first analysis)
        get-metric-val (fn [step i]
                         (let [root-data (nth (:roots step) i nil)]
                           (if root-data
                             (case metric
                               :cents (:deviation-contribution-cents root-data)
                               :proportion (:relative-to-dominant root-data)
                               (:deviation-contribution-cents root-data))
                             nil)))
        n-roots (count (:roots first-step))
        series (mapv (fn [i]
                       (->> analysis
                            (keep (fn [step]
                                    (let [v (get-metric-val step i)]
                                      (when (number? v) [(:n step) v]))))
                            vec))
                     (range n-roots))
        invalid-ns (->> analysis (remove :valid?) (map :n))
        invalid-range (when (seq invalid-ns)
                        [(apply min invalid-ns) (apply max invalid-ns)])]
    {:ns (mapv :n analysis)
     :series series
     :n-roots n-roots
     :invalid-range invalid-range
     :metric metric}))

;; ---------- Colores ----------
(defn hue-for [i]
  (mod (* i 0.61803398875) 1.0))

;; ---------- Dibujo ----------
(defn draw-plot
  [{:keys [series n-roots invalid-range ns metric]}]
  (q/background 15 15 20)
  (q/color-mode :hsb 360 100 100 100)

  (let [w (q/width)
        h (q/height)
        margin 55
        plot-w (- w (* 2 margin))
        plot-h (- h (* 2 margin))
        all-vals (mapcat (fn [pts] (map second pts)) series)
        y-min-raw (if (seq all-vals) (apply min all-vals) 0.0)
        y-max-raw (if (seq all-vals) (apply max all-vals) 1.0)
        pad (max 0.1 (* 0.15 (- y-max-raw y-min-raw)))
        y-min (- (min 0 y-min-raw) pad)
        y-max (+ (max 0 y-max-raw) pad)
        n-min (if (seq ns) (apply min ns) 0)
        n-max (if (seq ns) (apply max ns) 1)
        n-range (max 1 (- n-max n-min))
        y-range (max 1e-9 (- y-max y-min))
        x->px (fn [n] (+ margin (* plot-w (/ (- n n-min) n-range))))
        y->px (fn [v] (- h margin (* plot-h (/ (- v y-min) y-range))))

        closest-point (atom nil)
        hover-radius 12.0
        mx (q/mouse-x)
        my (q/mouse-y)]

    ;; 1. Zona sombreada
    (when invalid-range
      (let [[a b] invalid-range
            x1 (x->px a)
            x2 (x->px b)]
        (q/no-stroke)
        (q/fill 0 40 20)
        (q/rect x1 margin (- x2 x1) plot-h)))

    ;; 2. Ejes y grid
    (q/stroke 0 0 40)
    (q/stroke-weight 1)
    (q/line margin (y->px 0) (- w margin) (y->px 0))
    (q/line margin margin margin (- h margin))

    ;; Ticks Y
    (q/text-size 10)
    (q/text-align :right :center)
    (let [range-val (- y-max y-min)
          step (cond
                 (> range-val 100) 10
                 (> range-val 10) 1
                 (> range-val 1) 0.1
                 :else 0.01)
          start-v (Math/ceil (/ y-min step))]
      (loop [i start-v]
        (let [v (* i step)]
          (when (<= v y-max)
            (q/stroke 0 0 30)
            (q/line margin (y->px v) (- w margin) (y->px v))
            (q/fill 0 0 70)
            (q/text (if (< step 1) (format "%.2f" (double v)) (str (int v)))
                    (- margin 5) (y->px v))
            (recur (inc i))))))

    ;; Ticks X
    (q/text-align :center :top)
    (let [x-step (max 1 (int (/ n-range 10)))]
      (doseq [n ns]
        (when (zero? (mod n x-step))
          (q/fill 0 0 70)
          (q/text (str n) (x->px n) (+ h (- margin) 5)))))

    ;; Labels
    (q/fill 0 0 85)
    (q/text-size 12)
    (q/text-align :center :bottom)
    (q/text "n (step)" (+ margin (/ plot-w 2)) (- h 8))
    (q/push-matrix)
    (q/translate 15 (+ margin (/ plot-h 2)))
    (q/rotate (- (/ q/PI 2)))
    (q/text (if (= metric :cents) "Cents deviation" "Proportion (ρ)") 0 0)
    (q/pop-matrix)

    ;; 3. Dibujo de series
    (let [others (remove zero? (range n-roots))
          sorted-indices (concat
                          (sort-by (fn [i]
                                     (let [pts (nth series i)]
                                       (if (seq pts)
                                         (apply max (map #(Math/abs (double (second %))) pts))
                                         0)))
                                   > others)
                          [0])]
      (doseq [i sorted-indices]
        (let [pts (nth series i)
              h-val (* 360 (hue-for i))
              is-dominant? (zero? i)]
          (q/stroke h-val 80 95)
          (q/stroke-weight (if is-dominant? 3.5 1.5))
          (q/no-fill)

          ;; Líneas
          (doseq [[[n1 v1] [n2 v2]] (partition 2 1 pts)]
            (q/line (x->px n1) (y->px v1) (x->px n2) (y->px v2)))

          ;; Puntos y detección de hover
          (q/no-stroke)
          (q/fill h-val 80 95)
          (doseq [[n v] pts]
            (let [px (x->px n)
                  py (y->px v)
                  dist (q/dist mx my px py)]

              (when (and (< dist hover-radius)
                         (or (nil? @closest-point)
                             (< dist (:dist @closest-point))))
                (reset! closest-point {:dist dist :px px :py py :n n :val v :root i}))

              (if (and @closest-point (= (:root @closest-point) i) (= (:n @closest-point) n))
                (q/ellipse px py (if is-dominant? 12 9) (if is-dominant? 12 9))
                (q/ellipse px py (if is-dominant? 8 5) (if is-dominant? 8 5))))))))

    ;; 4. Leyenda flotante
    (when (and (pos? n-roots) (nil? @closest-point))
      (let [box-w 150
            box-h (+ 10 (* n-roots 18))
            box-x (- w margin box-w 10)
            box-y (+ margin 10)]
        (q/no-stroke)
        (q/fill 0 0 5 80)
        (q/rect box-x box-y box-w box-h 5)
        (q/stroke 0 0 40)
        (q/no-fill)
        (q/rect box-x box-y box-w box-h 5)

        (q/text-size 11)
        (q/text-align :left :top)
        (doseq [i (range n-roots)]
          (let [h-val (* 360 (hue-for i))
                y (+ box-y 10 (* i 18))]
            (q/no-stroke)
            (q/fill h-val 80 95)
            (q/rect (+ box-x 8) y 10 10)
            (q/fill 0 0 90)
            (q/text (str "root " i (when (zero? i) " (dom)"))
                    (+ box-x 26) (+ y -1))))))

    ;; 5. TOOLTIP
    (when-let [{:keys [px py n val root]} @closest-point]
      (let [tooltip-w 130
            tooltip-h 60
            tooltip-x (if (> px (- w tooltip-w 20)) (- px tooltip-w 10) (+ px 15))
            tooltip-y (if (< py tooltip-h) (+ py 15) (- py tooltip-h 15))]

        (q/no-stroke)
        (q/fill 0 0 5 230)
        (q/rect tooltip-x tooltip-y tooltip-w tooltip-h 5)
        (q/stroke 0 0 60)
        (q/no-fill)
        (q/rect tooltip-x tooltip-y tooltip-w tooltip-h 5)

        (q/text-size 11)
        (q/text-align :left :center)

        (q/fill (* 360 (hue-for root)) 80 95)
        (q/text (str "Root index: " root (when (zero? root) " (dom)"))
                (+ tooltip-x 10) (+ tooltip-y 15))

        (q/fill 0 0 90)
        (q/text (str "Step n: " n) (+ tooltip-x 10) (+ tooltip-y 31))

        (let [val-str (if (= metric :cents)
                        (format "Value: %.2f cents" (double val))
                        (format "Value: %.4f ρ" (double val)))]
          (q/text val-str (+ tooltip-x 10) (+ tooltip-y 47)))))))
;; ---------- Wrappers Quil ----------
(defn filter-by-n-range [analysis start-n end-n]
  (if (nil? end-n)
    analysis
    (filter #(<= start-n (:n %) end-n) analysis)))

(defn show-plot
  [analysis & {:keys [id title width height start-n end-n metric]
               :or {id :default-plot
                    title "Root Contributions"
                    width 1200 height 600
                    start-n 0
                    end-n nil
                    metric :cents}}]
  (let [filtered-analysis (filter-by-n-range analysis start-n end-n)
        new-state (extract-series filtered-analysis :metric metric)
        full-title (str title " [" (name metric) "] " start-n " to " (or end-n "end"))]

    (if-let [existing (get @open-plots id)]
      ;; SI EXISTE: Actualizar el átomo
      (let [{:keys [applet state-atom]} existing]
        (println "Actualizando ventana:" id)
        (reset! state-atom new-state)

        ;; Actualizar el título de la ventana (con try/catch por seguridad)
        (try
          (.setTitle (.getSurface applet) full-title)
          (catch Exception _ nil))

        ;; Forzamos el redibujado dentro del contexto de Quil
        (q/with-sketch applet
          (q/redraw)))

      ;; SI NO EXISTE: Crear ventana nueva
      (let [state-atom (atom new-state)
            applet (q/sketch
                    :title full-title
                    :size [width height]
                    ;; ELIMINADO: (q/no-loop)
                    :setup (fn [] nil)
                    :draw (fn [] (draw-plot @state-atom)))]
        (println "Creando nueva ventana:" id)
        (swap! open-plots assoc id {:applet applet :state-atom state-atom}))))
  nil)

(defn save-plot
  [analysis path & {:keys [width height start-n end-n metric]
                    :or {width 1200 height 600
                         start-n 0
                         end-n nil
                         metric :cents}}]
  (let [filtered-analysis (filter-by-n-range analysis start-n end-n)
        state (extract-series filtered-analysis :metric metric)]
    (q/sketch
     :size [width height]
     :setup (fn [] (q/no-loop) state)
     :draw (fn [s]
             (draw-plot s)
             (q/save path)
             (q/exit)))))

(comment
  (require '[erv.meru.recurrent-series :as meru.rs]
           '[erv.utils.core :refer [round2]])
  (zoom-plot analysis 30 200 :title "La Gran Explosión")
  (reset! open-plots {})
  (let [params {13 1, 4 3}
        seed (->> params keys (apply max) (range) (map (fn [_] (rand-int 20))))
        ;; seed [1 1 1 1 1 1 1]
        series (->>  (meru.rs/gen-recurrent-series {:params params
                                                    :seed seed})
                     (take 3300))
        name* (->> params (sort-by first) ((fn [[[a b] [c d]]] (format "%sHn-%s + %sHn-%s|%s" b a d c (str/join "-" seed)))))]

    (println seed name*)
    (def analysis
      (analyze-sequence-contributions params series))
    (def analysis-3
      (exact-root-contributions params series))

    #_(show-plot analysis :id :am  :metric :proportion)
    #_(show-plot analysis :id :a)
    (show-plot analysis-3 :id :ame  :metric :proportion
               ;; :start-n 9 :end-n 21
               )
    (show-plot analysis-3 :id :ae
               :start-n 300 :end-n 330)
    [seed (->> analysis (map (comp bigint :H_n)))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Farthest point sampling: encontrar series muy distintas con los mismo params

;; ============================================================
;; 1. Extraer la "huella temporal" de una semilla
;; ============================================================

(defn seed->features
  "Genera la serie desde la semilla, la analiza, y devuelve la huella
   temporal: un vector con las desviaciones en cents para los primeros 
   N pasos después del tramo inicial. Devuelve nil si la semilla es 
   inválida (ceros o coeficiente dominante nulo)."
  [params seed N]
  (try
    (let [k (apply max (keys params))
          _ (when (< (count seed) k)
              (throw (ex-info "seed demasiado corta" {})))
          _ (when (some zero? seed)
              (throw (ex-info "seed contiene ceros" {})))
          series (->> (meru.rs/gen-recurrent-series {:params params :seed seed})
                      (take (+ N k 1)))
          analysis (exact-root-contributions params series)]
      (->> analysis
           (drop k)
           (take N)
           (mapv (fn [step] (double (or (:deviation-cents step) 0.0))))))
    (catch Exception _ nil)))

;; ============================================================
;; 2. Distancia Euclídea (la métrica que captura la evolución)
;; ============================================================

(defn euclidean-dist [v1 v2]
  (Math/sqrt
   (reduce + (map (fn [a b]
                    (let [d (- a b)]
                      (* d d)))
                  v1 v2))))

;; ============================================================
;; 3. Función principal: buscar semillas distintas a una referencia
;; ============================================================

(defn find-different-seeds
  "Dada una semilla de referencia y un pool de candidatas, devuelve las k
   semillas cuyas evoluciones temporales (wobble en cents) son más distintas
   a la referencia.

   Argumentos:
     params          — fórmula de recurrencia {3 1.0, 2 1.0}
     reference-seed  — tu semilla actual, p. ej. [1 1 1]
     candidate-pool  — colección de semillas candidatas
     N               — longitud de la huella (cuántos pasos analizar)
     k               — cuántas semillas diferentes devolver"
  [params reference-seed candidate-pool N k]
  (let [ref-features (or (seed->features params reference-seed N)
                         (throw (ex-info "Semilla de referencia inválida"
                                         {:seed reference-seed})))
        candidates (->> candidate-pool
                        (remove #(= % reference-seed))
                        (keep (fn [seed]
                                (when-let [fv (seed->features params seed N)]
                                  {:seed seed :features fv}))))]
    (->> candidates
         (map (fn [{:keys [seed features]}]
                {:seed seed
                 :distance (euclidean-dist ref-features features)}))
         (sort-by :distance >)
         (take k)
         (mapv :seed))))

(comment

  ;; 1. Define la fórmula y tu semilla de referencia
  (def params {3 1.0, 2 1.0})
  (def mi-semilla [1 1 1])

  ;; 2. Genera un pool de candidatos (ej. 3000 semillas aleatorias)
  (def k (apply max (keys params)))
  (def pool
    (repeatedly 3000 #(vec (repeatedly k (fn [] (- (rand-int 30) 5))))))

  ;; 3. Encuentra las 5 semillas más diferentes en su evolución temporal
  ;; (usando una huella de 100 pasos)
  (def semillas-diferentes (find-different-seeds params mi-semilla pool 100 5))

  (println "Semillas encontradas:" semillas-diferentes)

  ;; Visualizar comparativamente
  (doseq [[i seed] (map-indexed (fn [i s] [(inc i) s]) semillas-diferentes)]
    (let [series (->> (meru.rs/gen-recurrent-series {:params params :seed seed})
                      (take 30))
          analysis (exact-root-contributions params series)]
      (show-plot analysis
                 :id (keyword (str "cmp-" i))
                 :start-n 8
                 :end-n 20
                 :title (str (if (zero? i) "REFERENCIA: " "DIFERENTE: ") seed)))))

;; ============================================================
;; 3. Farthest-Point Sampling (algoritmo greedy MaxMin)
;; ============================================================

(defn farthest-point-sampling
  "Dada una lista de items con :features, elige k items maximamente
   separados según dist-fn. Empieza por el item 0 (puedes aleatorizar
   el pool antes de pasarlo para variar el punto de partida)."
  [items dist-fn k]
  (let [items (vec items)
        n (count items)]
    (cond
      (zero? n) []
      (<= n k) items
      :else
      (let [first-f (:features (first items))
            init-dists (mapv #(dist-fn (:features %) first-f) items)]
        (loop [chosen [0]
               min-dists init-dists]
          (if (>= (count chosen) k)
            (vec (map #(nth items %) chosen))
            (let [next-idx (apply max-key #(nth min-dists %) (range n))
                  next-f (-> items (nth next-idx) :features)
                  new-min (mapv (fn [i old-d]
                                  (min old-d (dist-fn (:features (nth items i)) next-f)))
                                (range n) min-dists)]
              (recur (conj chosen next-idx) new-min))))))))

;; ============================================================
;; 4. Función principal: buscar un conjunto de semillas diferentes
;; ============================================================

(defn find-diverse-seeds
  "Dado un pool de semillas candidatas, devuelve k semillas cuyas 
   evoluciones temporales (wobble en cents) son maximamente distintas 
   entre sí.

   Argumentos:
     params    — fórmula de recurrencia {3 1.0, 2 1.0}
     seed-pool — colección de semillas candidatas
     N         — longitud de la huella (cuántos pasos analizar)
     k         — cuántas semillas devolver"
  [params seed-pool N k]
  (let [candidates (->> seed-pool
                        (keep (fn [seed]
                                (when-let [fv (seed->features params seed N)]
                                  {:seed seed :features fv}))))]
    (->> (farthest-point-sampling candidates euclidean-dist k)
         (mapv :seed))))

(comment
  (def params {13 1.0, 4 3.0})
  (def k (apply max (keys params)))

  ;; Genera un pool de 3000 candidatos aleatorios
  (def pool
    (repeatedly 3000 #(vec (repeatedly k (fn [] (- (rand-int 30) 5))))))

  ;; Encuentra 6 semillas con evoluciones temporales mutuamente distintas
  (def semillas-diversas (find-diverse-seeds params pool 100 6))

  (println "Semillas diversas:" semillas-diversas)

  (doseq [[i seed] (map-indexed (fn [i s] [(inc i) s]) semillas-diversas)]
    (let [series (->> (meru.rs/gen-recurrent-series {:params params :seed seed})
                      (take 30))
          analysis (exact-root-contributions params series)]
      (show-plot analysis
                 :id (keyword (str "cmp-" i))
                 :start-n 9
                 :end-n 25
                 :title (str (if (zero? i) "REFERENCIA: " "DIFERENTE: ") seed)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; convolucion de coeficientes
;; busca polinomios que generarn el mismo convergente

;; ============================================================
;; 1. Convertir recurrencia a polinomio (ya lo tienes)
;; ============================================================

(defn recurrence->polynomial [lag-coeff-map]
  (let [a (apply max (keys lag-coeff-map))
        init (vec (concat [1.0] (repeat a 0.0)))]
    (reduce-kv (fn [c lag coeff] (update c lag - coeff)) init lag-coeff-map)))

(defn polynomial->recurrence [P]
  (let [a (dec (count P))]
    (->> (range 1 (inc a))
         (filter #(not (zero? (nth P %))))
         (map (fn [i] [i (- (nth P i))]))
         (into {}))))

;; ============================================================
;; 2. Potencias de alpha mod P_base (coordenadas en Z[alpha])
;; ============================================================

(defn compute-power-vectors
  "Devuelve [vec_0, vec_1, ..., vec_max-N] donde vec_k son las coordenadas
   de alpha^k en la base [1, alpha, alpha^2, ..., alpha^{a-1}] (a = grado).
   P_base debe ser mónico, orden descendente: [1, p_1, ..., p_a]."
  [P_base max-N]
  (let [a (dec (count P_base))
        ;; alpha^a = -p_a - p_{a-1}*alpha - ... - p_1*alpha^{a-1}
        alpha-a (vec (reverse (map - (subvec P_base 1))))
        multiply-by-alpha
        (fn [v]
          (let [c-last (nth v (dec a))
                shifted (vec (cons 0 (butlast v)))]
            (reduce (fn [acc [j c]]
                      (update acc j + (* c-last c)))
                    shifted
                    (map-indexed vector alpha-a))))]
    (if (zero? a)
      [(vec [1])]
      (loop [vecs [(assoc (vec (repeat a 0)) 0 1)]
             k 0]
        (if (>= k max-N)
          vecs
          (recur (conj vecs (multiply-by-alpha (peek vecs))) (inc k)))))))

;; ============================================================
;; 3. Búsqueda de hermanas en tiempo polinomial
;; ============================================================

(defn find-2-term-sisters
  [P_base max-N]
  (let [a (dec (count P_base))
        vecs (compute-power-vectors P_base max-N)
        get-vec (fn [k] (nth vecs k))
        try-pair
        (fn [N m]
          (let [vN (get-vec N)
                vm (get-vec m)
                nz-idx (first (filter #(not (zero? (nth vm %))) (range 1 a)))]
            (when nz-idx
              (let [ratio (/ (double (nth vN nz-idx)) (double (nth vm nz-idx)))]
                (when (== ratio (Math/round ratio))
                  (let [B (long (Math/round ratio))]
                    (when (and (pos? B)
                               (every? (fn [i]
                                         (if (zero? (nth vm i))
                                           (zero? (nth vN i))
                                           (== (long (nth vN i)) (* B (long (nth vm i))))))
                                       (range 1 a)))
                      (let [A (- (long (first vN)) (* B (long (first vm))))]
                        (when (pos? A)
                          {:N N :m m :A A :B B
                           :recurrence {N A, (- N m) B}})))))))))]
    (when (pos? a)
      (for [N (range (inc a) (inc max-N))
            m (range 1 N)
            :let [r (try-pair N m)]
            :when r]
        r))))

(comment

  (def base {3 1.0, 2 1.0})             ; Número Plástico
  (def P (recurrence->polynomial base)) ; [1 0 -1 -1]

  (map :recurrence (find-2-term-sisters P 150))

  (-> res))









