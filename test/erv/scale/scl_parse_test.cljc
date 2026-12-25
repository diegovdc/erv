(ns erv.scale.scl-parse-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.scale.scl :as scl]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]))

(defn- r
  [numerator denominator]
  #?(:clj (/ numerator denominator)
     :cljs (exact/parse-ratio (str numerator "/" denominator))))

(def sample-scl
  "! sample.scl
!
Sample scale
 3
!
 3/2 fifth
 700.0 cents
 2/1
")

(deftest get-title-description-test
  (is (= "sample.scl" (scl/get-title sample-scl)))
  (is (= "Sample scale" (scl/get-description sample-scl))))

(deftest parse-scale-test
  (is (= [(r 3 2) 700.0 (r 2 1)]
         (scl/parse-scale sample-scl))))

(deftest get-scale-test
  (let [period (r 2 1)]
    (is (= [{:bounded-ratio 1 :bounding-period period}
            {:bounded-ratio (r 3 2) :bounding-period period}
            {:bounded-ratio (conv/cents->ratio 700.0)
             :bounding-period period}]
           (scl/get-scale sample-scl)))))

(deftest parse-scl-test
  (let [period (r 2 1)]
    (is (= {:meta {:size 3
                   :scl/name "sample.scl"
                   :scl/description "Sample scale"}
            :scale [{:bounded-ratio 1 :bounding-period period}
                    {:bounded-ratio (r 3 2) :bounding-period period}
                    {:bounded-ratio (conv/cents->ratio 700.0)
                     :bounding-period period}]}
           (scl/parse-scl sample-scl)))))
