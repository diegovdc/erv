(ns erv.utils.conversions
  (:require
   [clojure.math :refer [log]]
   [erv.utils.core :refer [decompose-ratio factorize-ratio round2]]
   [erv.utils.exact :as exact.utils]))

(defn ratio->cents [ratio]
  (-> (log (exact.utils/->native ratio)) (/ (log 2)) (* 1200)))

(defn cents->ratio [cents]
  (-> (/ cents 1200) (* (Math/log 2)) Math/exp))

(defn cps->midi [cps]
  (-> (/ cps 220)
      Math/log
      (/ (Math/log 2))
      (* 12)
      (+ 57)))

(defn midi->cps [midi]
  (-> midi
      (- 57)
      (/ 12)
      (* (Math/log 2))
      Math/exp
      (* 220)))

(def ^:private note-names
  ["C" "C#" "D" "D#" "E" "F" "F#" "G" "G#" "A" "A#" "B"])

(defn- get-octave [midi]
  (-> midi (/ 12) (- 2) int))

(defn midi->name [midi]
  (let [midi* (Math/round (float midi))
        octave (get-octave midi)]
    (str (nth note-names (mod midi* 12))
         octave)))

(defn midi->name*
  "If note is not exactly in 12ET it adds a suffix to the note with the upwards deviation in cents.
  i.e. 60.4 -> C3+40"
  [midi]
  (let [deviation (->
                   midi
                   (exact.utils/->native)
                   (mod  1)
                   (->> (round2 2))
                   (* 100)
                   int)
        octave (get-octave midi)]
    (str (nth note-names (mod (int midi) 12))
         octave
         (when-not (= 0 deviation) (str "+" deviation)))))

(defn cps->name [cps] (-> cps cps->midi midi->name))

(defn cps->name*
  "If note is not exactly in 12ET it adds a suffix to the note with the upwards deviation in cents.
  i.e. 441 -> A.04"
  [cps]
  (-> cps cps->midi midi->name*))

(def ^:private letter-names
  ["C" "D" "E" "F" "G" "A" "B"])

(def ^:private natural-semitones
  [0 2 4 5 7 9 11])

(def ^:private prime-note-steps
  "Prime -> [diatonic letter steps, semitone steps].

  These are the common limit-based spelling conventions:
  3 fifth, 5 major third, 7 minor seventh, 11 fourth (superfourth),
  13 minor sixth (neutral sixth), 17 minor second, 19 minor third,
  23 augmented fourth, 29 minor seventh, 31 major seventh,
  37 major second, 41 major third, 43 fourth, 47 fifth,
  53 major sixth."
  {3  [4 7]
   5  [2 4]
   7  [6 10]
   11 [3 5]
   13 [5 8]
   17 [1 1]
   19 [2 3]
   23 [3 6]
   29 [6 10]
   31 [6 11]
   37 [1 2]
   41 [2 4]
   43 [3 5]
   47 [4 7]
   53 [5 9]})

(def ^:private middle-c-cps
  (midi->cps 60))

(defn- supported-prime?
  [prime]
  (or (= prime 2)
      (contains? prime-note-steps prime)))

(defn- prime-exponents
  [ratio]
  (when-not (decompose-ratio ratio)
    (throw (ex-info "cps->name2 expects a positive integer or ratio"
                    {:ratio ratio})))
  (let [{:keys [numer denom]} (factorize-ratio ratio)
        numer-counts (frequencies (map exact.utils/->native numer))
        denom-counts (frequencies (map exact.utils/->native denom))]
    (reduce (fn [exponents [prime exponent]]
              (update exponents prime (fnil - 0) exponent))
            numer-counts
            denom-counts)))

(defn- note-steps
  [exponents]
  (reduce
   (fn [[letters semitones] [prime exponent]]
     (if (= prime 2)
       [letters semitones]
       (if-let [[letter-step semitone-step] (get prime-note-steps prime)]
         [(+ letters (* exponent letter-step))
          (+ semitones (* exponent semitone-step))]
         (throw (ex-info "No note-name convention for this prime"
                         {:prime prime
                          :supported-primes (sort (keys prime-note-steps))})))))
   [0 0]
   exponents))

(defn- spell-note
  [letters semitones]
  (let [letter-index (mod letters 7)
        raw-accidental (- (mod semitones 12)
                          (nth natural-semitones letter-index))
        accidental (cond
                     (> raw-accidental 6) (- raw-accidental 12)
                     (< raw-accidental -6) (+ raw-accidental 12)
                     :else raw-accidental)]
    (str (nth letter-names letter-index)
         (if (neg? accidental)
           (apply str (repeat (- accidental) "b"))
           (apply str (repeat accidental "#"))))))

(defn- cents-deviation
  [ratio semitones]
  (let [actual (mod (ratio->cents ratio) 1200)
        nominal (* 100 (mod semitones 12))
        difference (- actual nominal)]
    (cond
      (> difference 600) (- difference 1200)
      (< difference -600) (+ difference 1200)
      :else difference)))

(defn- cents-suffix
  [deviation]
  (let [cents #?(:clj (Math/round deviation)
                 :cljs (js/Math.round deviation))]
    (when-not (zero? cents)
      (if (pos? cents)
        (str "+" cents)
        (str cents)))))

(defn cps->name2
  "Name a ratio relative to C = 1/1 using prime-factor spelling.

  Each prime is represented by its conventional interval:
  3 fifth, 5 major third, 7 minor seventh, 11 superfourth,
  13 neutral sixth, 17 large semitone, 19 minor third, 23 wide tritone.
  29 minor seventh, 31 major seventh, 37 major second, 41 major third,
  43 fourth, 47 fifth, 53 major sixth.
  Prime 2 is treated as an octave and does not change the pitch class.

  A signed deviation from 12-tone equal temperament is appended in cents.
  Ratios containing primes above 53 fall back to `cps->name*`, using middle C
  (MIDI 60) as the reference for 1/1.

  Examples:
    (cps->name2 5/4) => \"E-14\"
    (cps->name2 9/5) => \"Bb+18\""
  [ratio]
  (let [exponents (prime-exponents ratio)
        supported? (every? supported-prime? (keys exponents))]
    (if supported?
      (let [[letters semitones] (note-steps exponents)]
        (str (spell-note letters semitones)
             (cents-suffix (cents-deviation ratio semitones))))
      (cps->name* (* middle-c-cps (exact.utils/->native ratio))))))

(comment
  (midi->name* 60.1)
  (cps->name* 444))
