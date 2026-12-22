(ns erv.mos.core-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.mos.core :as core]
   [erv.mos.degrees :as degrees]
   [erv.mos.ratios :as ratios]
   [erv.mos.submos :as submos]))

(deftest facade-test
  (let [mos [1 2 2 1 2 2 2]]
    (is (= (degrees/make-mos 12 7)
           (core/make-mos 12 7)))
    (is (= (map :pattern (submos/make-all 5 mos))
           (map :pattern (core/make-all 5 mos))))
    (is (= (ratios/gen->scale-data-vec 3 2 {:max-len 2})
           (core/gen->scale-data-vec 3 2 {:max-len 2})))))
