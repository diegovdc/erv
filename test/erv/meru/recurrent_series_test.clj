(ns erv.meru.recurrent-series-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.math.pascals-triangle :as pascals-triangle]
   [erv.meru.recurrent-series :as subject]
   [erv.types :refer [MeruRecurrentSeriesData]]
   [malli.core :as m]))

(deftest recurrent-series-test
  (testing "The Malli type is up to date"
    (let [data (subject/recurrent-series
                {:seed [1 1 1]
                 :formula :meta-slendro})]
      (is (m/validate MeruRecurrentSeriesData data)
          (m/explain MeruRecurrentSeriesData data))))
  (testing "Basic usage"
    (let [meta-slendro-series {:convergence-double 1.32471795724,
                               :convergence 115778063/87398274,
                               :convergence-index 70,
                               :series [1 1 1 2 2 3 4 5 7 9 12 16 21 28 37 49 65 86 114 151 200 265 351 465 616 816 1081 1432 1897 2513 3329 4410 5842 7739 10252 13581 17991 23833 31572 41824 55405 73396 97229 128801 170625 226030 299426 396655 525456 696081 922111 1221537 1618192 2143648 2839729 3761840 4983377 6601569 8745217 11584946 15346786 20330163 26931732 35676949 47261895 62608681 82938844 109870576 145547525 192809420 255418101 338356945 448227521 593775046 786584466 1042002567]}]
      (testing "Can use a `:seed`  and a `:formula`"
        (is (= meta-slendro-series
               (-> (subject/recurrent-series {:seed [1 1 1]
                                              :formula :meta-slendro})
                   (select-keys [:convergence-double :convergence :convergence-index :series])))))
      (testing "Can use a `:seed`  and a custom configuration of indexes and an operation for apply the values of the indexes."
        (is (= meta-slendro-series
               (-> (subject/recurrent-series {:seed [1 1 1]
                                              :i1 2
                                              :i2 3
                                              :f (fn [a b] (+ a b))})
                   (select-keys [:convergence-double :convergence :convergence-index :series]))))))))

(deftest gen-recurrent-series-test
  (is (= [1 1 11 111 1121]
         (take 5 (subject/gen-recurrent-series
                  {:seed [1 1]
                   :params {1 10, 2 1}
                   :max-len 2})))))
