(ns archive.scala-test
  (:require
   [archive.scala :as scala]
   [clojure.test :refer [deftest is testing]]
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
 3/2
 700.0
 2/1
")

(deftest parse-scl-test
  (testing "reads title and description"
    (is (= "sample.scl" (scala/get-title sample-scl)))
    (is (= "Sample scale" (scala/get-description sample-scl))))
  (testing "parses ratios, cents, and trailing labels"
    (is (= [(r 3 2) 700.0 (r 2 1)]
           (scala/parse-scale sample-scl)))
    (is (= [(r 3 2) (r 2 1)]
           (scala/parse-scale
            "! labels.scl
!
Labels
 2
!
 3/2 fifth
 2/1 octave")))))

(deftest get-scale-test
  (let [period (r 2 1)]
    (is (= [{:bounded-ratio 1 :bounding-period period}
            {:bounded-ratio (r 3 2) :bounding-period period}
            {:bounded-ratio (conv/cents->ratio 700.0)
             :bounding-period period}]
           (scala/get-scale sample-scl)))))

(deftest parse-file-test
  (is (= {:meta {:scale :scala-archive
                 :source scala/source
                 :size 3
                 :filename "sample.scl"
                 :description "Sample scale"}
          :scale (scala/get-scale sample-scl)}
         (scala/parse-file sample-scl))))

(deftest keyword->camel-test
  (is (= "scaleName" (scala/keyword->camel :scale-name))))
