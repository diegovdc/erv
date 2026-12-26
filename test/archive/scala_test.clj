(ns archive.scala-test
  (:require
   [archive.scala :as scala]
   [clojure.test :refer [deftest is testing]]
   [erv.utils.conversions :as conv]))

(defn- r
  [numerator denominator]
  (/ numerator denominator))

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
  (is (= {:meta {:id "e86257596f0024ecd88b8daac90981bf223c36990ee3c85daf23a6756d777321"
                 :scale :scala-archive
                 :source scala/source
                 :size 3
                 :filename "sample.scl"
                 :description "Sample scale"
                 :content sample-scl}
          :scale (scala/get-scale sample-scl)}
         (scala/parse-file sample-scl))))

(deftest sha-256-test
  (is (= "e86257596f0024ecd88b8daac90981bf223c36990ee3c85daf23a6756d777321"
         (scala/sha-256 sample-scl)))
  (is (= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
         (scala/sha-256 ""))))

(deftest keyword->camel-test
  (is (= "scaleName" (scala/keyword->camel :scale-name))))
