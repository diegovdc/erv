(ns erv.utils.conversions-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.utils.conversions :as subject]
   [erv.utils.exact :as exact.utils]))

(deftest ratio->cents-test
  (is (= 701.9550008653874
         (subject/ratio->cents (exact.utils/parse-ratio "3/2")))))

(deftest cps->name2-test
  (doseq [[ratio expected]
          [["1/1" "C"]
           ["3/2" "G+2"]
           ["4/3" "F-2"]
           ["5/4" "E-14"]
           ["9/5" "Bb+18"]
           ["7/4" "Bb-31"]
           ["11/8" "F+51"]
           ["13/8" "Ab+41"]
           ["17/16" "Db+5"]
           ["19/16" "Eb-2"]
           ["23/16" "F#+28"]
           ["25/16" "G#-27"]
           ["29/16" "Bb+30"]
           ["31/16" "B+45"]
           ["37/32" "D+51"]
           ["41/32" "E+29"]
           ["43/32" "F+12"]
           ["47/32" "G-34"]
           ["53/32" "A-26"]
           ["59/32" "A#3+59"]
           ["5/1" "E-14"]
           ["9/10" "Bb+18"]]]
    (is (= expected
           (subject/cps->name2 (exact.utils/parse-ratio ratio)))
        ratio)))
