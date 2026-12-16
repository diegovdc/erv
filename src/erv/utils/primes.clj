(ns erv.utils.primes)

;; ---------- primality (deterministic for < 2^64, probabilistic above) ----------

(def ^:private small-primes [2 3 5 7 11 13 17 19 23 29 31 37])

(defn- modpow [^BigInteger a ^BigInteger e ^BigInteger m]
  (.modPow a e m))

(defn prime? [^BigInteger n]
  (cond
    (neg? (.compareTo n BigInteger/TWO)) false       ;; n < 2
    (.equals n BigInteger/TWO)            true        ;; n = 2
    (not (.testBit n 0))                  false       ;; even → composite
    :else
    (let [n-1 (.subtract n BigInteger/ONE)
          s   (loop [s 0, d n-1]
                (if (.testBit d 0)
                  s
                  (recur (inc s) (.shiftRight d 1))))
          d   (.shiftRight n-1 s)]
      (boolean
       (every?
        (fn [a]
          (let [a (BigInteger/valueOf a)]
            (if (>= (.compareTo a n) 0)
              true
              (let [x (modpow a d n)]
                (loop [x x, r 1]
                  (cond
                    (.equals x BigInteger/ONE) true
                    (.equals x n-1)            true
                    (>= r s)                   false
                    :else (recur (.mod (modpow x BigInteger/TWO n) n) (inc r))))))))
        small-primes)))))

;; ---------- Pollard rho with Brent's cycle detection ----------

(defn- brent-factor [^BigInteger n]
  (let [c (BigInteger/valueOf (inc (rand-int 1000000)))]
    (loop [y (BigInteger/valueOf (inc (rand-int 1000)))
           r 1
           q BigInteger/ONE
           g BigInteger/ONE
           m 128]
      (if (.equals g BigInteger/ONE)
        (let [x y
              ys (loop [i 0, y y]
                   (if (< i r) (recur (inc i) (.mod (.add (.multiply y y) c) n)) y))
              [y q g] (loop [k 0, y ys, q q, g g]
                        (if (and (< k r) (.equals g BigInteger/ONE))
                          (let [ys y
                                lim (min m (- r k))
                                [y q] (loop [i 0, y y, q q]
                                        (if (< i lim)
                                          (let [y' (.mod (.add (.multiply y y) c) n)
                                                diff (.abs (.subtract x y'))
                                                q' (.mod (.multiply q diff) n)]
                                            (recur (inc i) y' q'))
                                          [y q]))
                                g (.gcd q n)]
                            (recur (+ k m) y q g))
                          [y q g]))]
          (if (.equals g BigInteger/ONE)
            (recur y (* 2 r) BigInteger/ONE g m)
            g))
        g))))

;; ---------- recursive factorization ----------

(declare factor-bigint)

(defn factor-bigint [^BigInteger n]
  (cond
    (.equals n BigInteger/ONE) []
    (prime? n)                 [n]
    (not (.testBit n 0)) (cons BigInteger/TWO (factor-bigint (.shiftRight n 1)))
    :else
    (let [d (brent-factor n)]
      (if (or (.equals d n) (.equals d BigInteger/ONE))
        ;; rho failed; retry
        (recur n)
        (concat (factor-bigint d) (factor-bigint (.divide n d)))))))

;; ---------- public API ----------

(defn prime-factors
  "Returns sorted vector of BigInteger prime factors with multiplicity."
  [n]
  (if (zero? n)
    []
    (let [^BigInteger bn (biginteger (abs n))]
      (vec (sort (factor-bigint bn))))))



