(ns erv.mos.zig-zag-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.mos.zig-zag :as subject]
   [erv.utils.exact :as exact.utils]))

(deftest zig-zag-test
  (is (= '("1" "1/2" "1/3" "2/5" "3/7" "4/9" "5/11" "6/13" "11/24")
         (exact.utils/make-readable
          (subject/zig-zag 2 (exact.utils/parse-ratio "11/8")))))
  (is (= '("1" "1/2" "1/3" "2/5")
         (exact.utils/make-readable
          (subject/zig-zag 2 (exact.utils/parse-ratio "11/8")
                           {:max-denom 5})))))

(deftest mos-sizes-test
  (is (= [2 3 5 7]
         (vec (subject/mos-sizes (exact.utils/parse-ratio "3/2")
                                 {:max-zig-zags 5
                                  :max-len 10}))))
  (is (= [2 3 5 8 11 19 27]
         (vec (subject/mos-sizes (exact.utils/parse-ratio "2")
                                 {:period 3
                                  :max-len 30}))))
  (is (= [2 3 5 7]
         (vec (subject/mos-sizes (exact.utils/parse-ratio "3/2")
                                 {:max-zig-zags 5
                                  :max-len 10
                                  :max-denom 10})))))
