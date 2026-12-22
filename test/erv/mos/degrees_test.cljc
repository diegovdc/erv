(ns erv.mos.degrees-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.mos.degrees :as subject]))

(deftest make-mos-test
  (is (= [[12]
          [7 5]
          [2 5 5]
          [2 2 3 2 3]
          [2 2 2 1 2 2 1]
          [1 1 1 1 1 1 1 1 1 1 1 1]]
         (subject/make-mos 12 7))))

(deftest degree-mos?-test
  (is (subject/degree-mos? [2 2 1 2 2 2 1]))
  (is (not (subject/degree-mos? [1 2 3])))
  (is (subject/mos? [2 2 1 2 2 2 1])))
