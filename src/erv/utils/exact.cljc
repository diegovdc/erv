(ns erv.utils.exact
  "Parse numbers into ratios using `gfredericks/exact`. Also provides helpers for working around `exact` based numbers."
  (:require
   #?(:cljs [clojure.math :refer [pow]])
   [clojure.string :as str]
   [clojure.walk :as walk]
   [com.gfredericks.exact :as e]))

(defn- parseable-ratio?
  [s]
  (boolean (when (string? s)
             (re-matches #"^-?\d+(/-?\d+)?$" s))))

(defn parse-ratio
  [ratio-str]
  (when-not (parseable-ratio? ratio-str)
    (throw (ex-info "Cannot parse string into a ratio or an integer"
                    {:ratio-str ratio-str})))
  (let [[numer denom]
        (->> (str/split ratio-str #"/")
             (map (comp e/string->integer)))]
    (e// numer (or denom e/ONE))))

(defn ->exact
  "If on a `cljs` environment:
  Turn `x` into an `exact` integer or ratio.  If the value is already and instance of those,
  return the value as is."
  [x]
  #?(:clj x
     :cljs (cond
             (e/integer? x) x
             (e/ratio? x) x
             (int? x) (e/native->integer x)
             (parseable-ratio? x) (parse-ratio x)
             :else (throw (ex-info "Don't know how to turn value into `exact` instance"
                                   {:value x})))))

#?(:cljs
   (defn- exact-integer->mantissa-exponent
     [n]
     (let [s (e/integer->string n)
           negative? (str/starts-with? s "-")
           digits (if negative? (subs s 1) s)
           len (count digits)
           keep (min 15 len)
           mantissa (js/parseFloat (subs digits 0 keep))]
       [(if negative? -1 1) mantissa (- len keep)])))

(defn exact-ratio->number
  "Convert an exact ratio to a native double.

  ClojureScript uses scaled 15-digit mantissas so exact ratios whose numerator
  and denominator exceed the safe-integer range still convert without overflow."
  [eratio]
  #?(:clj (/ (-> eratio
                 e/numerator
                 e/integer->native)
             (-> eratio
                 e/denominator
                 e/integer->native))
     :cljs (let [[n-sign n-mantissa n-exp]
                 (exact-integer->mantissa-exponent (e/numerator eratio))
                 [d-sign d-mantissa d-exp]
                 (exact-integer->mantissa-exponent (e/denominator eratio))]
             (* (* n-sign d-sign)
                (/ n-mantissa d-mantissa)
                (pow 10 (- n-exp d-exp))))))

#_(exact-ratio->number (e// (e/native->integer 2)
                            (e/native->integer 3)))
#_(number? (e// (e/native->integer 2)
                (e/native->integer 3)))
(defn ->native
  [x]
  (cond
    (number? x) x
    (e/integer? x) (e/integer->native x)
    (e/ratio? x) (exact-ratio->number x)
    :else (throw (ex-info "Don't know how to turn value into number"
                          {:value x}))))

(defn exact?
  [x]
  (or (e/integer? x) (e/ratio? x)))

(defn parse-ratios
  "Parses a string of ratios separated by `,` or whitespaces"
  [ratios-str]
  (->> (str/split ratios-str #"[,|\s]")
       (remove empty?)
       (map parse-ratio)))

#_(parse-scale "1   3/2\n 8/7")

(defn exact->string
  [exact-int-or-ratio]
  (cond
    (e/ratio? exact-int-or-ratio) (str
                                   (e/numerator exact-int-or-ratio)
                                   "/"
                                   (e/denominator exact-int-or-ratio))
    (e/integer? exact-int-or-ratio) (e/integer->string exact-int-or-ratio)
    :else (throw (ex-info "Don't know how to parse ratio"
                          {:value exact-int-or-ratio}))))

#_(map print-ratio (parse-scale "1   3/2\n 8/7"))

(defn make-readable
  "Takes a walkeable structure and converts all exact instances to a readable string"
  [coll]
  (walk/postwalk
   (fn [x]
     (if (or (e/integer? x) (e/ratio? x))
       (exact->string x)
       x))
   coll))

#?(:cljs
   (defn- decimal-string->exact
     [s]
     (let [negative? (str/starts-with? s "-")
           unsigned (if negative? (subs s 1) s)
           [mantissa exponent-str] (str/split unsigned #"[eE]" 2)
           [whole fraction] (str/split mantissa #"\." 2)
           fraction (or fraction "")
           digits (str whole fraction)
           scale (- (if exponent-str (js/parseInt exponent-str 10) 0)
                    (count fraction))
           numerator (str (when negative? "-") digits)]
       (if (neg? scale)
         (parse-ratio (str numerator "/1" (apply str (repeat (- scale) "0"))))
         (parse-ratio (str numerator (apply str (repeat scale "0"))))))))

#?(:cljs
   (defn rationalize
     "Convert a finite JavaScript number to an exact integer or ratio.

     With one argument, the number's decimal string is parsed exactly. With
     `decimal-places`, the number is first rounded with `toFixed` to that many
     decimal places. This avoids native-integer scaling and correctly handles
     scientific notation."
     ([x]
      (when-not (and (number? x) (js/isFinite x))
        (throw (ex-info "Can only rationalize finite numbers" {:value x})))
      (decimal-string->exact (str x)))
     ([x decimal-places]
      (when-not (and (number? x) (js/isFinite x))
        (throw (ex-info "Can only rationalize finite numbers" {:value x})))
      (when-not (and (int? decimal-places) (<= 0 decimal-places))
        (throw (ex-info "`decimal-places` must be a non-negative integer"
                        {:decimal-places decimal-places})))
      (decimal-string->exact (.toFixed x decimal-places)))))
