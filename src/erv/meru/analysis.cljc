(ns erv.meru.analysis
  "Analysis helpers for linear recurrences used in Meru scale research.

  Includes characteristic-polynomial construction and Durand-Kerner root
  finding, convergence classification, per-root contribution analysis with
  first-order Taylor approximations and leave-one-out comparisons, plotting,
  farthest-point seed sampling, and polynomial sibling search. Repeated
  characteristic roots are currently rejected explicitly because the
  contribution model assumes distinct roots."
  (:require [clojure.string :as str]
            [quil.core :as q]
            [erv.meru.recurrent-series :as meru.rs]
            [erv.utils.complex :refer [->Complex c-abs c-add c-div c-mul c-pow
                                       c-sub]]))
;;;;;;;;;;;;;;;;;;
;; * Polynomial evaluation and Durand-Kerner
;;;;;;;;;;;;;;;;;;

(defn- eval-poly
  "Evaluate a polynomial with descending coefficients at complex `x` using Horner's method."
  [coeffs x]
  (reduce (fn [acc c] (c-add (c-mul acc x) (->Complex c 0.0)))
          (->Complex 0 0) coeffs))

(defn- remove-at
  "Return `coll` with the element at `idx` removed."
  [coll idx]
  (concat (take idx coll) (drop (inc idx) coll)))

(def ^:private duplicate-root-tolerance
  "Roots closer than this are treated as repeated or numerically indistinguishable."
  1e-2)

(defn- ensure-distinct-roots!
  "Reject repeated or numerically indistinguishable characteristic roots.

  The current analysis models each root with a separate `c_i * lambda_i^n`
  term, so it requires distinct roots. This is a known limitation that can be
  removed by extending the model to `n^j * lambda_i^n` terms and solving a
  confluent Vandermonde system."
  [roots]
  (let [roots (vec roots)
        closest-pair
        (->> (for [i (range (count roots))
                   j (range (inc i) (count roots))]
               (let [distance (c-abs (c-sub (nth roots i) (nth roots j)))]
                 [i j distance]))
             (sort-by (fn [[_ _ distance]] distance))
             first)]
    (when (and closest-pair
               (< (nth closest-pair 2) duplicate-root-tolerance))
      (let [[i j distance] closest-pair]
        (throw (ex-info
                (str "Repeated or numerically indistinguishable characteristic roots are not supported yet. "
                     "This is a known limitation that can be fixed by extending the model to n^j * lambda^n "
                     "terms and solving a confluent Vandermonde system.")
                {:root-indices [i j]
                 :roots [(nth roots i) (nth roots j)]
                 :distance distance
                 :tolerance duplicate-root-tolerance}))))
    roots))

(defn- find-roots
  "Find the complex roots of a polynomial using the simultaneous Durand-Kerner
  method.

  `coeffs` are in descending order. Options:
    :iterations           number of iterations (default 300).
    :residual-tolerance   maximum allowed |p(root)| (default 1e-6).

  Throws when roots are repeated or numerically indistinguishable, or when the
  residual tolerance is not reached."
  [coeffs & {:keys [iterations residual-tolerance]
             :or {iterations 300 residual-tolerance 1e-6}}]
  (let [n (dec (count coeffs))
        initial-roots (map (fn [k]
                             (let [base (->Complex 0.4 0.9)]
                               (reduce c-mul (->Complex 1 0) (repeat k base))))
                           (range n))
        roots (vec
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
                     (recur new-roots (inc i))))))
        roots (ensure-distinct-roots! roots)
        max-residual (if (seq roots)
                       (apply max (map #(c-abs (eval-poly coeffs %)) roots))
                       0.0)]
    (when-not (<= max-residual residual-tolerance)
      (throw (ex-info
              (str "Durand-Kerner did not converge to the requested residual tolerance; "
                   "the computed roots may be inaccurate. This is a numerical limitation that can be "
                   "improved by increasing :iterations or using a more robust root finder.")
              {:coeffs coeffs
               :iterations iterations
               :max-residual max-residual
               :residual-tolerance residual-tolerance})))
    roots))

(defn recurrence->polynomial
  "Convert a recurrence map of `{lag coefficient}` into the characteristic
  polynomial in descending coefficient order.

  For example, `{3 1, 2 1}` becomes `[1.0 0.0 -1.0 -1.0]`, representing
  x^3 - x - 1."
  [lag-coeff-map]
  (let [max-lag (apply max (keys lag-coeff-map))
        initial-vector (vec (concat [1.0] (repeat max-lag 0.0)))]
    (reduce-kv
     (fn [coeffs lag coeff] (update coeffs lag - coeff))
     initial-vector
     lag-coeff-map)))

;;;;;;;;;;;;;;;;;;
;; ** Classify convergence
;;;;;;;;;;;;;;;;;;
(defn classify-convergence
  "Classify forward and backward convergence of a linear recurrence.

  Forward convergence is determined by the largest-magnitude characteristic
  root; backward convergence is determined by the smallest non-zero root. A
  real positive dominant root gives convergence, while a complex root produces
  oscillation.

  Returns a map with `:forward` and `:backward` entries, each containing
  `:converges?`, `:dominant-value`, and `:oscillates?`. For `:backward`,
  `:dominant-value` is the reciprocal of the smallest-magnitude root.

  Options:
    :tolerance  numerical tolerance (default 1e-6)."
  [lag-coeff-map & {:keys [tolerance] :or {tolerance 1e-6}}]
  (let [coeffs (recurrence->polynomial lag-coeff-map)
        roots (find-roots coeffs)
        roots-with-mag (map (fn [r] {:root r :mag (c-abs r)}) roots)

            ;; Dominant forward root (largest magnitude)
        max-root (apply max-key :mag roots-with-mag)

            ;; Dominant backward root (smallest non-zero magnitude)
        min-root (apply min-key :mag (filter #(> (:mag %) tolerance) roots-with-mag))

            ;; Forward analysis
        fwd-real? (< (abs (:im (:root max-root))) tolerance)
        fwd-pos? (pos? (:re (:root max-root)))
        fwd-converges? (and fwd-real? fwd-pos?)

            ;; Backward analysis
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
  "Return the dominant root value of the first converging direction, checking
  forward convergence before backward convergence. Returns nil if neither
  direction converges."
  [lag-coeff-map & {:keys [_tolerance] :as opts}]
  (->> (classify-convergence lag-coeff-map opts)
       vals
       (filter :converges?)
       first
       :dominant-value))

(comment
  (classify-convergence {1 1.0, 2 1.0})
  (get-convergence {1 1.0, 2 1.0}))

;;;;;;;;;;;;;;;;;;
;; * Polynomial root analysis
;;;;;;;;;;;;;;;;;;

;; ---------- Complex linear solver (Gaussian elimination) ----------
(defn- solve-complex-system
  "Solve the complex linear system `A x = b` using Gaussian elimination with
  partial pivoting."
  [A b]
  (let [n (count A)
        aug (mapv (fn [row val] (conj row val)) A b)]
    (loop [mat aug, col 0]
      (if (>= col n)
        (loop [sol (vec (repeat n (->Complex 0 0))), row (dec n)]
          (if (< row 0)
            sol
            (let [sum (reduce c-add (->Complex 0 0)
                              (map-indexed (fn [i v] (c-mul v (nth sol (+ row 1 i))))
                                           (subvec (nth mat row) (inc row) n)))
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

(defn- roots->constants
  "Solve the Vandermonde system for the coefficients `c_i` in
  `H_n = sum(c_i * root_i^n)` from the characteristic roots and the first `k`
  sequence values."
  [roots seeds]
  (let [roots (ensure-distinct-roots! roots)
        k (count roots)
        ;; Vandermonde system: H_n = sum_i c_i * root_i^n, n = 0..k-1.
        A (mapv (fn [n] (mapv #(c-pow % n) roots)) (range k))
        b (mapv (fn [s] (->Complex s 0.0)) seeds)]
    (solve-complex-system A b)))

;; ============================================================
;; 4. Canonical order: descending magnitude, tie-broken by imaginary part
;; ============================================================
(defn- sort-roots-canonical
  "Sort roots by descending magnitude (dominant root first), breaking ties by
  descending imaginary part, and apply the same permutation to their constants.

  Returns `{:roots ..., :constants ...}`."
  [roots constants]
  (let [paired (mapv vector roots constants)
        sorted (sort-by (fn [[r _]] [(- (c-abs r)) (- (:im r))]) paired)]
    {:roots (mapv first sorted)
     :constants (mapv second sorted)}))

;; ============================================================
;; 5. Conversion to cents
;; ============================================================
(def ^:private ^:const CENTS-COEFF
  "Cents per natural-log unit: 1200 / ln 2, approximately 1731.234."
  (* 1200 (/ 1 (Math/log 2.0))))
(def ^:private ^:const AUDIBLE-THRESHOLD
  "Relative root magnitude below which a contribution is considered inaudible."
  0.003)

(defn- cents
  "Convert a ratio to cents (1200 cents per octave) using `log2(ratio)`."
  [ratio]
  (* 1200 (/ (Math/log (double ratio)) (Math/log 2.0))))

;;;;;;;;;;;;;;;;;;
;; ** Analysis v.1
;; prefer v2 (see below)
;;;;;;;;;;;;;;;;;;

(defn analyze-sequence-contributions
  "Compute a first-order Taylor approximation of each characteristic root's
  contribution to every step in `sequence`.

  This is the linear (first-order Taylor) approximation (v1);
  `exact-root-contributions` computes leave-one-out contributions instead.

  Options:
    :threshold         magnitude threshold for audible contributions
    :rho-linear-limit  maximum non-dominant magnitude for the linear
                       approximation (default 0.1)."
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
        ;; Relative term for root i at step n: (c_i/c_0) * (λ_i/λ_0)^n.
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
             mags    (mapv c-abs ts) ;; mags[0] = 1 exactly
             rhos    mags            ;; relative to the dominant root

             dev-contribs
             (mapv (fn [i]
                     (if (zero? i)
                       0.0 ;; FIX: dominant root is always 0.0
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
          :valid? linear-valid? ;; alias for extract-series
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

;;;;;;;;;;;;;;;;;;
;; ** Analysis v.2
;;;;;;;;;;;;;;;;;;

(defn exact-root-contributions
  "Compute each characteristic root's contribution by recomputing the interval
  cents with that root removed (leave-one-out in ratio space).

  The dominant root (canonical index 0) is defined to contribute 0.0. Returns
  one map per step in `sequence`."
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
        ratios   (mapv #(c-div % dominant) roots)       ;; λ_i / λ_1
        c-ratios (mapv #(c-div % dominant-c) constants) ;; c_i / c_1
        ;; Relative term for root i at step n: (c_i/c_0) * (λ_i/λ_0)^n.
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
                                 0.0 ;; FIX: dominant root is 0.0 by convention
                                 (when s-all-p
                                   (let [ts-wo  (assoc ts i (->Complex 0.0 0.0))
                                         tsp-wo (assoc ts-prev i (->Complex 0.0 0.0))
                                         c-wo   (cents-ratio (sum-all ts-wo)
                                                             (sum-all tsp-wo))]
                                     (when (and tot-cents c-wo)
                                       (- tot-cents c-wo))))))
                             (range k))
             mags      (mapv c-abs ts) ;; mags[0] = 1 exactly
              ;; FIX: rhos = mags, since mags[0] = 1 (relative to dominant = magnitude)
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

(defn- summarise
  "Build a rounded summary table for analysis steps.

  Each row contains `:n`, `:H_n`, `:deviation-cents`, `:root-contribs`, and
  `:valid?`. `:root-contribs` is in canonical root order with the dominant root
  at index 0.

  Options:
    :decimals  number of decimal places to keep (default 2)."
  [analysis & {:keys [decimals] :or {decimals 2}}]
  (let [factor (Math/pow 10.0 decimals)
        round-to (fn [v]
                   (when (number? v)
                     (/ (Math/round (* (double v) factor)) factor)))]
    (mapv (fn [{:keys [n H_n deviation-cents valid? roots]}]
            {:n n
             :H_n H_n
             :deviation-cents (round-to deviation-cents)
             :root-contribs (mapv #(round-to (:deviation-contribution-cents %)) roots)
             :valid? valid?})
          analysis)))

;;;;;;;;;;;;;;;;;;
;; * Plots for root analysis
;;;;;;;;;;;;;;;;;;

;; Global registry of open plot windows
(defonce open-plots (atom {}))

;; ---------- Series extraction ----------
(defn- extract-series
  "Convert analysis steps into plotting data.

  Returns `{:ns ..., :series ..., :n-roots ..., :invalid-range ..., :metric ...}`,
  where each series is a vector of `[n value]` pairs.

  Options:
    :metric  `:cents` (default) or `:proportion` (relative root magnitude,
             not normalized to sum to 1)."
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

;; ---------- Colors ----------
(defn- hue-for
  "Return the deterministic HSB hue for root index `i` using golden-angle spacing."
  [i]
  (mod (* i 0.61803398875) 1.0))

;; ---------- Drawing ----------
(defn- draw-plot
  "Draw a root-contribution plot for the state returned by `extract-series`."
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

    ;; 1. Shaded region
    (when invalid-range
      (let [[a b] invalid-range
            x1 (x->px a)
            x2 (x->px b)]
        (q/no-stroke)
        (q/fill 0 40 20)
        (q/rect x1 margin (- x2 x1) plot-h)))

    ;; 2. Axes and grid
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
    (q/text (if (= metric :cents) "Cents deviation" "Relative magnitude (ρ)") 0 0)
    (q/pop-matrix)

    ;; 3. Series drawing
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

          ;; Lines
          (doseq [[[n1 v1] [n2 v2]] (partition 2 1 pts)]
            (q/line (x->px n1) (y->px v1) (x->px n2) (y->px v2)))

          ;; Points and hover detection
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

    ;; 4. Floating legend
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
;; ---------- Quil wrappers ----------
(defn- filter-by-n-range
  "Return analysis steps with `:n` between `start-n` and `end-n` inclusive.
  A nil `end-n` returns `analysis` unchanged."
  [analysis start-n end-n]
  (if (nil? end-n)
    analysis
    (filter #(<= start-n (:n %) end-n) analysis)))

(defn show-plot
  "Open or update a Quil window showing `analysis`.

  Windows are reused by `:id`. Options: `:title`, `:width`, `:height`,
  `:start-n`, `:end-n` (nil for no upper bound), and `:metric`."
  [analysis & {:keys [id title width height start-n end-n metric]
               :or {id :default-plot
                    title "Root Contributions"
                    width 1200 height 600
                    start-n 0
                    end-n nil
                    metric :cents}}]
  (let [filtered-analysis (filter-by-n-range analysis start-n end-n)
        new-state (extract-series filtered-analysis :metric metric)
        full-title (str title " ["
                        (case metric
                          :proportion "relative magnitude"
                          (name metric))
                        "] " start-n " to " (or end-n "end"))]

    (if-let [existing (get @open-plots id)]
      ;; If present: update the state atom
      (let [{:keys [applet state-atom]} existing]
        (println "Updating window:" id)
        (reset! state-atom new-state)

        ;; Update window title (try/catch for safety)
        (try
          (.setTitle (.getSurface applet) full-title)
          (catch Exception _ nil))

        ;; Force redraw within the Quil context
        (q/with-sketch applet
          (q/redraw)))

      ;; If missing: create a new window
      (let [state-atom (atom new-state)
            applet (q/sketch
                    :title full-title
                    :size [width height]
                    ;; Removed: (q/no-loop)
                    :setup (fn [] (q/frame-rate 1))
                    :draw (fn [] (draw-plot @state-atom)))]
        (println "Creating new window:" id)
        (swap! open-plots assoc id {:applet applet :state-atom state-atom}))))
  nil)

(defn- save-plot
  "Render `analysis` to an image at `path` using Quil.

  Options: `:width`, `:height`, `:start-n`, `:end-n`, and `:metric`."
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
  (require '[erv.meru.recurrent-series :as meru.rs])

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

    (show-plot analysis-3 :id :ame  :metric :proportion
               ;; :start-n 9 :end-n 21
               )
    (show-plot analysis-3 :id :ae
               :start-n 300 :end-n 330)))

;;;;;;;;;;;;;;;;;;
;; * Seeds
;; Farthest-point sampling: find very different series with the same params
;;;;;;;;;;;;;;;;;;

(defn- seed->features
  "Return an N-step deviation fingerprint (a feature vector) for a seed, or nil
  when the seed is invalid.

  An invalid seed is shorter than the recurrence's maximum lag or contains zero.
  The fingerprint consists of the cents deviations after the initial `k` terms
  and is used for Euclidean distance calculations between seeds."
  [params seed N]
  (try
    (let [k (apply max (keys params))
          _ (when (< (count seed) k)
              (throw (ex-info "seed is too short" {})))
          _ (when (some zero? seed)
              (throw (ex-info "seed contains zeros" {})))
          series (->> (meru.rs/gen-recurrent-series {:params params :seed seed})
                      (take (+ N k 1)))
          analysis (exact-root-contributions params series)]
      (->> analysis
           (drop k)
           (take N)
           (mapv (fn [step] (double (or (:deviation-cents step) 0.0))))))
    (catch Exception _ nil)))

(defn- euclidean-dist
  "Euclidean distance between two numeric vectors `v1` and `v2`."
  [v1 v2]
  (Math/sqrt
   (reduce + (map (fn [a b]
                    (let [d (- a b)]
                      (* d d)))
                  v1 v2))))

;; ============================================================
;; 3. Main function: find seeds different from a reference
;; ============================================================

(defn find-different-seeds
  "Return up to `k` candidate seeds whose N-step deviation fingerprints are
  farthest from `reference-seed` in Euclidean feature space.

  `params` is a recurrence coefficient map, `candidate-pool` is a collection of
  seeds, `N` is the fingerprint length, and `k` is the number of seeds to return.
  Invalid candidates are ignored; an invalid reference seed throws."
  [params reference-seed candidate-pool N k]
  (let [ref-features (or (seed->features params reference-seed N)
                         (throw (ex-info "Invalid reference seed"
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

  ;; 1. Define the formula and your reference seed
  (def params {3 1.0, 2 1.0})
  (def my-seed [1 1 1])

  ;; 2. Generate a candidate pool (e.g. 3000 random seeds)
  (def k (apply max (keys params)))
  (def pool
    (repeatedly 3000 #(vec (repeatedly k (fn [] (- (rand-int 30) 5))))))

  ;; 3. Find the 5 seeds whose temporal evolution is most different
  ;; (using a 100-step fingerprint)
  (def different-seeds (find-different-seeds params my-seed pool 100 5))

  (println "Seeds found:" different-seeds)

  ;; Visualize comparatively
  (doseq [[i seed] (map-indexed (fn [i s] [(inc i) s]) different-seeds)]
    (let [series (->> (meru.rs/gen-recurrent-series {:params params :seed seed})
                      (take 30))
          analysis (exact-root-contributions params series)]
      (show-plot analysis
                 :id (keyword (str "cmp-" i))
                 :start-n 8
                 :end-n 20
                 :title (str (if (zero? i) "REFERENCE: " "DIFFERENT: ") seed)))))

;; ============================================================
;; 3. Farthest-point sampling (greedy MaxMin algorithm)
;; ============================================================

(defn- farthest-point-sampling
  "Choose `k` items from `items` with maximally separated `:features`, using
  greedy farthest-point (MaxMin) sampling.

  Starts with the first item, so shuffle the input to vary the result. `dist-fn`
  receives two feature vectors."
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
;; 4. Main function: find a diverse set of seeds
;; ============================================================

(defn find-diverse-seeds
  "Return `k` valid seeds from `seed-pool` whose N-step deviation fingerprints
  are maximally separated from each other by farthest-point sampling.

  `params` is a recurrence coefficient map, `seed-pool` is a collection of
  seeds, `N` is the fingerprint length, and `k` is the number of seeds to return."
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

  ;; Generate a pool of 3000 random candidates
  (def pool
    (repeatedly 3000 #(vec (repeatedly k (fn [] (- (rand-int 30) 5))))))

  ;; Find 6 seeds with mutually distinct temporal evolutions
  (def diverse-seeds (find-diverse-seeds params pool 100 6))

  (println "Diverse seeds:" diverse-seeds)

  (doseq [[i seed] (map-indexed (fn [i s] [(inc i) s]) diverse-seeds)]
    (let [series (->> (meru.rs/gen-recurrent-series {:params params :seed seed})
                      (take 30))
          analysis (exact-root-contributions params series)]
      (show-plot analysis
                 :id (keyword (str "cmp-" i))
                 :start-n 9
                 :end-n 25
                 :title (str (if (zero? i) "REFERENCE: " "DIFFERENT: ") seed)))))

;;;;;;;;;;;;;;;;;;
;; * Polynomial siblings
;;;;;;;;;;;;;;;;;;

(defn- polynomial->recurrence
  "Convert descending polynomial coefficients into a `{lag coefficient}`
  recurrence map.

  The leading coefficient is assumed to be 1 and omitted; recurrence
  coefficients are the negated polynomial coefficients. For example,
  `[1 0 -1 -1]` becomes `{2 1, 3 1}`."
  [P]
  (let [a (dec (count P))]
    (->> (range 1 (inc a))
         (filter #(not (zero? (nth P %))))
         (map (fn [i] [i (- (nth P i))]))
         (into {}))))

;; ============================================================
;; 2. Powers of alpha mod P_base (coordinates in Z[alpha])
;; ============================================================

(defn- compute-power-vectors
  "Return coordinates of alpha^0 through alpha^max-N modulo `P_base`, expressed
  in the basis [1, alpha, ..., alpha^(a-1)], where `a` is the degree of `P_base`.

  `P_base` must be monic and in descending coefficient order. These power
  vectors are used for polynomial-factor tests in the quotient ring."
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
;; 3. Sister search in polynomial time
;; ============================================================

(defn find-2-term-sisters
  "Find two-term recurrences whose characteristic polynomial is a multiple of
  `P_base`.

  Returns a seq of maps with `:N`, `:m`, `:A`, `:B`, and `:recurrence`, where
  the characteristic polynomial is `x^N - B*x^m - A` and `:recurrence` is
  `{N A, (- N m) B}`. Power vectors in the quotient ring make this a polynomial
  divisibility test."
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

  (def base {3 1.0, 2 1.0})             ; Plastic number
  (def P (recurrence->polynomial base)) ; [1 0 -1 -1]

  ;; TODO: seems like this is missing some polynomials
  (map :recurrence (find-2-term-sisters P 150)))









