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
           (subject/zig-zag 3 11/8))))
  (testing "Honors max-denom"
    (is (= '(1 1/2 1/3 2/5)
           (subject/zig-zag 2 11/8 {:max-denom 5}))))
  (testing "Max-denom above all denominators matches the default"
    (is (= (subject/zig-zag 2 11/8)
           (subject/zig-zag 2 11/8 {:max-denom 100})))))

(deftest mos-sizes-test
  (testing "Default maximums"
    (is (= [2 3 4 7 10 13 16 19 22 25 28 31 59 87]
           (subject/mos-sizes 5/4))))
  (testing "Respects max-zig-zags and max-len"
    (is (= [2 3 5 7]
           (subject/mos-sizes 3/2 {:max-zig-zags 5
                                   :max-len 10}))))
  (testing "Supports max-denom"
    (is (= [2 3 5 7]
           (subject/mos-sizes 3/2 {:max-zig-zags 5
                                   :max-len 10
                                   :max-denom 10})))))

(deftest mos-sizes-forwards-max-denom-test
  (let [captured (atom nil)]
    (with-redefs [subject/zig-zag
                  (fn [_ _ opts]
                    (reset! captured opts)
                    [[]])]
      (subject/mos-sizes 3/2 {:max-denom 10})
      (is (= 10 (:max-denom @captured))))))

(deftest mos-sizes-large-partial-quotient-test
  (is (= (vec (range 2 101))
         (vec (subject/mos-sizes 2000121985/1000000000
                                 {:max-zig-zags 100
                                  :max-len 100
                                  :max-denom 100})))))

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

(deftest period-reduction-test
  (testing "Generators above the period normalize before zig-zagging"
    (is (= (subject/pattern-1-over-x 10 3 {:period 2})
           (subject/pattern-1-over-x 10 3/2 {:period 2})))
    (is (= (subject/zig-zag 10 3 {:period 2})
           (subject/zig-zag 10 3/2 {:period 2}))))
  (testing "MOS sizes match the bounded generator"
    (is (= (subject/mos-sizes 3/2 {:max-zig-zags 20})
           (subject/mos-sizes 3 {:max-zig-zags 20})))
    (is (= (subject/mos-sizes 5/4 {:max-zig-zags 20})
           (subject/mos-sizes 5 {:max-zig-zags 20})))))
