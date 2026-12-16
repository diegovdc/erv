(ns erv.utils.complex
  (:require
   [clojure.math :refer [sqrt]]))

;; --- 1. ARITMÉTICA COMPLEJA BÁSICA ---
(defrecord Complex [re im])
(defn c-add [a b] (->Complex (+ (:re a) (:re b)) (+ (:im a) (:im b))))
(defn c-sub [a b] (->Complex (- (:re a) (:re b)) (- (:im a) (:im b))))
(defn c-mul [a b]
  (->Complex (- (* (:re a) (:re b)) (* (:im a) (:im b)))
             (+ (* (:re a) (:im b)) (* (:im a) (:re b)))))
(defn c-div [a b]
  (let [den (+ (* (:re b) (:re b)) (* (:im b) (:im b)))]
    (->Complex (/ (+ (* (:re a) (:re b)) (* (:im a) (:im b))) den)
               (/ (- (* (:im a) (:re b)) (* (:re a) (:im b))) den))))
(defn c-abs [a] (sqrt (+ (* (:re a) (:re a)) (* (:im a) (:im a)))))
(defn c-pow [a n]
  (loop [result (->Complex 1 0), base a, exp n]
    (if (zero? exp) result
        (recur (if (odd? exp) (c-mul result base) result)
               (c-mul base base)
               (quot exp 2)))))
