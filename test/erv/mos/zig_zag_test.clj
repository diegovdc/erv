(ns erv.mos.zig-zag-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.mos.zig-zag :as subject]
   [erv.mos.core :refer [gen->scale-data-vec]]
   [erv.utils.core :refer [decompose-ratio]]))

(defn- zig-zag-sizes
  [generator period max-len]
  (->> (subject/zig-zag 100 generator {:period period})
       (map (comp :denom decompose-ratio))
       (drop 1)
       (take-while #(<= % max-len))))

(defn- valid-mos-sizes
  [generator period max-len]
  (->> (gen->scale-data-vec generator period
                             {:sizes (range 1 (inc max-len))})
       (map (comp :size :meta))))

(deftest mediant-test
  (testing "Mediant of two ratios"
    (is (= 1/3 (subject/mediant 1/2 0)))
    (is (= 2/5 (subject/mediant 1/3 1/2)))))

(deftest z-test
  (is (= [1 1/2 1/3 1/4]
         (subject/z 1 0 3))))

(deftest zig-zag-test
  (testing "Generates the expected mediant sequence for an 11/8 generator"
    (is (= '(1 1/2 1/3 2/5 3/7 4/9 5/11 6/13 11/24)
           (subject/zig-zag 2 11/8))))
  (testing "Increasing max-zig-zags extends the sequence"
    (is (= '(1 1/2 1/3 2/5 3/7 4/9 5/11 6/13 11/24 17/37)
           (subject/zig-zag 3 11/8)))))

(deftest mos-sizes-test
  (testing "Default maximums"
    (is (= [2 3 4 7 10 13 16 19 22 25 28 31 59 87]
           (subject/mos-sizes 5/4))))
  (testing "Respects max-zig-zags and max-len"
    (is (= [2 3 5 7]
           (subject/mos-sizes 3/2 {:max-zig-zags 5
                                   :max-len 10})))))

(deftest zig-zag-matches-mos-sizes-test
  (testing "generator 11/8 with period 2"
    (is (= (zig-zag-sizes 11/8 2 24)
           (valid-mos-sizes 11/8 2 24))))
  (testing "generator 2 with period 3"
    (is (= (zig-zag-sizes 2 3 30)
           (valid-mos-sizes 2 3 30))))
  (testing "generator 5/4 with period 3/2"
    (is (= (zig-zag-sizes 5/4 3/2 20)
           (valid-mos-sizes 5/4 3/2 20)))))
