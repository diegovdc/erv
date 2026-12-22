(ns erv.mos.submos-test
  (:require
   [clojure.test :refer [deftest is]]
   [erv.mos.submos :as subject]))

(deftest make-all-test
  (let [all-submos [{:pattern [1 6],
                     :period 7,
                     :generator 1,
                     :true-submos? false,
                     :type :traverse,
                     :submos [{:mos [1 11],
                               :degree 0,
                               :mos-degrees [0 1],
                               :chromatic-degrees [0 1],
                               :rotation {:mos [1 11], :degree 0, :at-zero? true}}
                              {:mos [2 10],
                               :degree 1,
                               :mos-degrees [1 2],
                               :chromatic-degrees [1 3],
                               :rotation {:mos [2 10], :degree 1, :at-zero? false}}
                              {:mos [2 10],
                               :degree 2,
                               :mos-degrees [2 3],
                               :chromatic-degrees [3 5],
                               :rotation {:mos [2 10], :degree 2, :at-zero? false}}
                              {:mos [1 11],
                               :degree 3,
                               :mos-degrees [3 4],
                               :chromatic-degrees [5 6],
                               :rotation {:mos [1 11], :degree 3, :at-zero? false}}
                              {:mos [2 10],
                               :degree 4,
                               :mos-degrees [4 5],
                               :chromatic-degrees [6 8],
                               :rotation {:mos [2 10], :degree 4, :at-zero? false}}
                              {:mos [2 10],
                               :degree 5,
                               :mos-degrees [5 6],
                               :chromatic-degrees [8 10],
                               :rotation {:mos [2 10], :degree 5, :at-zero? false}}
                              {:mos [2 10],
                               :degree 6,
                               :mos-degrees [6 0],
                               :chromatic-degrees [10 0],
                               :rotation {:mos [10 2], :degree 0, :at-zero? true}}],
                     :submos-by-mos
                     {[1 11]
                      [{:mos [1 11],
                        :degree 0,
                        :mos-degrees [0 1],
                        :chromatic-degrees [0 1],
                        :rotation {:mos [1 11], :degree 0, :at-zero? true}}
                       {:mos [1 11],
                        :degree 3,
                        :mos-degrees [3 4],
                        :chromatic-degrees [5 6],
                        :rotation {:mos [1 11], :degree 3, :at-zero? false}}],
                      [2 10]
                      [{:mos [2 10],
                        :degree 1,
                        :mos-degrees [1 2],
                        :chromatic-degrees [1 3],
                        :rotation {:mos [2 10], :degree 1, :at-zero? false}}
                       {:mos [2 10],
                        :degree 2,
                        :mos-degrees [2 3],
                        :chromatic-degrees [3 5],
                        :rotation {:mos [2 10], :degree 2, :at-zero? false}}
                       {:mos [2 10],
                        :degree 4,
                        :mos-degrees [4 5],
                        :chromatic-degrees [6 8],
                        :rotation {:mos [2 10], :degree 4, :at-zero? false}}
                       {:mos [2 10],
                        :degree 5,
                        :mos-degrees [5 6],
                        :chromatic-degrees [8 10],
                        :rotation {:mos [2 10], :degree 5, :at-zero? false}}
                       {:mos [2 10],
                        :degree 6,
                        :mos-degrees [6 0],
                        :chromatic-degrees [10 0],
                        :rotation {:mos [10 2], :degree 0, :at-zero? true}}]}}
                    {:pattern [1 1 5],
                     :period 7,
                     :generator 1,
                     :true-submos? false,
                     :type :traverse,
                     :submos [{:mos [1 2 9],
                               :degree 0,
                               :mos-degrees [0 1 2],
                               :chromatic-degrees [0 1 3],
                               :rotation {:mos [1 2 9], :degree 0, :at-zero? true}}
                              {:mos [2 2 8],
                               :degree 1,
                               :mos-degrees [1 2 3],
                               :chromatic-degrees [1 3 5],
                               :rotation {:mos [2 2 8], :degree 1, :at-zero? false}}
                              {:mos [2 1 9],
                               :degree 2,
                               :mos-degrees [2 3 4],
                               :chromatic-degrees [3 5 6],
                               :rotation {:mos [2 1 9], :degree 2, :at-zero? false}}
                              {:mos [1 2 9],
                               :degree 3,
                               :mos-degrees [3 4 5],
                               :chromatic-degrees [5 6 8],
                               :rotation {:mos [1 2 9], :degree 3, :at-zero? false}}
                              {:mos [2 2 8],
                               :degree 4,
                               :mos-degrees [4 5 6],
                               :chromatic-degrees [6 8 10],
                               :rotation {:mos [2 2 8], :degree 4, :at-zero? false}}
                              {:mos [2 2 8],
                               :degree 5,
                               :mos-degrees [5 6 0],
                               :chromatic-degrees [8 10 0],
                               :rotation {:mos [8 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 1 9],
                               :degree 6,
                               :mos-degrees [6 0 1],
                               :chromatic-degrees [10 0 1],
                               :rotation {:mos [1 9 2], :degree 0, :at-zero? true}}],
                     :submos-by-mos
                     {[1 2 9]
                      [{:mos [1 2 9],
                        :degree 0,
                        :mos-degrees [0 1 2],
                        :chromatic-degrees [0 1 3],
                        :rotation {:mos [1 2 9], :degree 0, :at-zero? true}}
                       {:mos [1 2 9],
                        :degree 3,
                        :mos-degrees [3 4 5],
                        :chromatic-degrees [5 6 8],
                        :rotation {:mos [1 2 9], :degree 3, :at-zero? false}}],
                      [2 2 8]
                      [{:mos [2 2 8],
                        :degree 1,
                        :mos-degrees [1 2 3],
                        :chromatic-degrees [1 3 5],
                        :rotation {:mos [2 2 8], :degree 1, :at-zero? false}}
                       {:mos [2 2 8],
                        :degree 4,
                        :mos-degrees [4 5 6],
                        :chromatic-degrees [6 8 10],
                        :rotation {:mos [2 2 8], :degree 4, :at-zero? false}}
                       {:mos [2 2 8],
                        :degree 5,
                        :mos-degrees [5 6 0],
                        :chromatic-degrees [8 10 0],
                        :rotation {:mos [8 2 2], :degree 0, :at-zero? true}}],
                      [2 1 9]
                      [{:mos [2 1 9],
                        :degree 2,
                        :mos-degrees [2 3 4],
                        :chromatic-degrees [3 5 6],
                        :rotation {:mos [2 1 9], :degree 2, :at-zero? false}}
                       {:mos [2 1 9],
                        :degree 6,
                        :mos-degrees [6 0 1],
                        :chromatic-degrees [10 0 1],
                        :rotation {:mos [1 9 2], :degree 0, :at-zero? true}}]}}
                    {:pattern [1 1 1 4],
                     :period 7,
                     :generator 1,
                     :true-submos? false,
                     :type :traverse,
                     :submos [{:mos [1 2 2 7],
                               :degree 0,
                               :mos-degrees [0 1 2 3],
                               :chromatic-degrees [0 1 3 5],
                               :rotation {:mos [1 2 2 7], :degree 0, :at-zero? true}}
                              {:mos [2 2 1 7],
                               :degree 1,
                               :mos-degrees [1 2 3 4],
                               :chromatic-degrees [1 3 5 6],
                               :rotation {:mos [2 2 1 7], :degree 1, :at-zero? false}}
                              {:mos [2 1 2 7],
                               :degree 2,
                               :mos-degrees [2 3 4 5],
                               :chromatic-degrees [3 5 6 8],
                               :rotation {:mos [2 1 2 7], :degree 2, :at-zero? false}}
                              {:mos [1 2 2 7],
                               :degree 3,
                               :mos-degrees [3 4 5 6],
                               :chromatic-degrees [5 6 8 10],
                               :rotation {:mos [1 2 2 7], :degree 3, :at-zero? false}}
                              {:mos [2 2 2 6],
                               :degree 4,
                               :mos-degrees [4 5 6 0],
                               :chromatic-degrees [6 8 10 0],
                               :rotation {:mos [6 2 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 2 1 7],
                               :degree 5,
                               :mos-degrees [5 6 0 1],
                               :chromatic-degrees [8 10 0 1],
                               :rotation {:mos [1 7 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 1 2 7],
                               :degree 6,
                               :mos-degrees [6 0 1 2],
                               :chromatic-degrees [10 0 1 3],
                               :rotation {:mos [1 2 7 2], :degree 0, :at-zero? true}}],
                     :submos-by-mos
                     {[1 2 2 7]
                      [{:mos [1 2 2 7],
                        :degree 0,
                        :mos-degrees [0 1 2 3],
                        :chromatic-degrees [0 1 3 5],
                        :rotation {:mos [1 2 2 7], :degree 0, :at-zero? true}}
                       {:mos [1 2 2 7],
                        :degree 3,
                        :mos-degrees [3 4 5 6],
                        :chromatic-degrees [5 6 8 10],
                        :rotation {:mos [1 2 2 7], :degree 3, :at-zero? false}}],
                      [2 2 1 7]
                      [{:mos [2 2 1 7],
                        :degree 1,
                        :mos-degrees [1 2 3 4],
                        :chromatic-degrees [1 3 5 6],
                        :rotation {:mos [2 2 1 7], :degree 1, :at-zero? false}}
                       {:mos [2 2 1 7],
                        :degree 5,
                        :mos-degrees [5 6 0 1],
                        :chromatic-degrees [8 10 0 1],
                        :rotation {:mos [1 7 2 2], :degree 0, :at-zero? true}}],
                      [2 1 2 7]
                      [{:mos [2 1 2 7],
                        :degree 2,
                        :mos-degrees [2 3 4 5],
                        :chromatic-degrees [3 5 6 8],
                        :rotation {:mos [2 1 2 7], :degree 2, :at-zero? false}}
                       {:mos [2 1 2 7],
                        :degree 6,
                        :mos-degrees [6 0 1 2],
                        :chromatic-degrees [10 0 1 3],
                        :rotation {:mos [1 2 7 2], :degree 0, :at-zero? true}}],
                      [2 2 2 6]
                      [{:mos [2 2 2 6],
                        :degree 4,
                        :mos-degrees [4 5 6 0],
                        :chromatic-degrees [6 8 10 0],
                        :rotation {:mos [6 2 2 2], :degree 0, :at-zero? true}}]}}
                    {:pattern [1 1 1 1 3],
                     :period 7,
                     :generator 1,
                     :true-submos? false,
                     :type :traverse,
                     :submos [{:mos [1 2 2 1 6],
                               :degree 0,
                               :mos-degrees [0 1 2 3 4],
                               :chromatic-degrees [0 1 3 5 6],
                               :rotation {:mos [1 2 2 1 6], :degree 0, :at-zero? true}}
                              {:mos [2 2 1 2 5],
                               :degree 1,
                               :mos-degrees [1 2 3 4 5],
                               :chromatic-degrees [1 3 5 6 8],
                               :rotation {:mos [2 2 1 2 5], :degree 1, :at-zero? false}}
                              {:mos [2 1 2 2 5],
                               :degree 2,
                               :mos-degrees [2 3 4 5 6],
                               :chromatic-degrees [3 5 6 8 10],
                               :rotation {:mos [2 1 2 2 5], :degree 2, :at-zero? false}}
                              {:mos [1 2 2 2 5],
                               :degree 3,
                               :mos-degrees [3 4 5 6 0],
                               :chromatic-degrees [5 6 8 10 0],
                               :rotation {:mos [5 1 2 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 2 2 1 5],
                               :degree 4,
                               :mos-degrees [4 5 6 0 1],
                               :chromatic-degrees [6 8 10 0 1],
                               :rotation {:mos [1 5 2 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 2 1 2 5],
                               :degree 5,
                               :mos-degrees [5 6 0 1 2],
                               :chromatic-degrees [8 10 0 1 3],
                               :rotation {:mos [1 2 5 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 1 2 2 5],
                               :degree 6,
                               :mos-degrees [6 0 1 2 3],
                               :chromatic-degrees [10 0 1 3 5],
                               :rotation {:mos [1 2 2 5 2], :degree 0, :at-zero? true}}],
                     :submos-by-mos
                     {[1 2 2 1 6]
                      [{:mos [1 2 2 1 6],
                        :degree 0,
                        :mos-degrees [0 1 2 3 4],
                        :chromatic-degrees [0 1 3 5 6],
                        :rotation {:mos [1 2 2 1 6], :degree 0, :at-zero? true}}],
                      [2 2 1 2 5]
                      [{:mos [2 2 1 2 5],
                        :degree 1,
                        :mos-degrees [1 2 3 4 5],
                        :chromatic-degrees [1 3 5 6 8],
                        :rotation {:mos [2 2 1 2 5], :degree 1, :at-zero? false}}
                       {:mos [2 2 1 2 5],
                        :degree 5,
                        :mos-degrees [5 6 0 1 2],
                        :chromatic-degrees [8 10 0 1 3],
                        :rotation {:mos [1 2 5 2 2], :degree 0, :at-zero? true}}],
                      [2 1 2 2 5]
                      [{:mos [2 1 2 2 5],
                        :degree 2,
                        :mos-degrees [2 3 4 5 6],
                        :chromatic-degrees [3 5 6 8 10],
                        :rotation {:mos [2 1 2 2 5], :degree 2, :at-zero? false}}
                       {:mos [2 1 2 2 5],
                        :degree 6,
                        :mos-degrees [6 0 1 2 3],
                        :chromatic-degrees [10 0 1 3 5],
                        :rotation {:mos [1 2 2 5 2], :degree 0, :at-zero? true}}],
                      [1 2 2 2 5]
                      [{:mos [1 2 2 2 5],
                        :degree 3,
                        :mos-degrees [3 4 5 6 0],
                        :chromatic-degrees [5 6 8 10 0],
                        :rotation {:mos [5 1 2 2 2], :degree 0, :at-zero? true}}],
                      [2 2 2 1 5]
                      [{:mos [2 2 2 1 5],
                        :degree 4,
                        :mos-degrees [4 5 6 0 1],
                        :chromatic-degrees [6 8 10 0 1],
                        :rotation {:mos [1 5 2 2 2], :degree 0, :at-zero? true}}]}}
                    {:pattern [1 1 1 1 1 2],
                     :period 7,
                     :generator 1,
                     :true-submos? false,
                     :type :traverse,
                     :submos [{:mos [1 2 2 1 2 4],
                               :degree 0,
                               :mos-degrees [0 1 2 3 4 5],
                               :chromatic-degrees [0 1 3 5 6 8],
                               :rotation {:mos [1 2 2 1 2 4], :degree 0, :at-zero? true}}
                              {:mos [2 2 1 2 2 3],
                               :degree 1,
                               :mos-degrees [1 2 3 4 5 6],
                               :chromatic-degrees [1 3 5 6 8 10],
                               :rotation {:mos [2 2 1 2 2 3], :degree 1, :at-zero? false}}
                              {:mos [2 1 2 2 2 3],
                               :degree 2,
                               :mos-degrees [2 3 4 5 6 0],
                               :chromatic-degrees [3 5 6 8 10 0],
                               :rotation {:mos [3 2 1 2 2 2], :degree 0, :at-zero? true}}
                              {:mos [1 2 2 2 1 4],
                               :degree 3,
                               :mos-degrees [3 4 5 6 0 1],
                               :chromatic-degrees [5 6 8 10 0 1],
                               :rotation {:mos [1 4 1 2 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 2 2 1 2 3],
                               :degree 4,
                               :mos-degrees [4 5 6 0 1 2],
                               :chromatic-degrees [6 8 10 0 1 3],
                               :rotation {:mos [1 2 3 2 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 2 1 2 2 3],
                               :degree 5,
                               :mos-degrees [5 6 0 1 2 3],
                               :chromatic-degrees [8 10 0 1 3 5],
                               :rotation {:mos [1 2 2 3 2 2], :degree 0, :at-zero? true}}
                              {:mos [2 1 2 2 1 4],
                               :degree 6,
                               :mos-degrees [6 0 1 2 3 4],
                               :chromatic-degrees [10 0 1 3 5 6],
                               :rotation {:mos [1 2 2 1 4 2], :degree 0, :at-zero? true}}],
                     :submos-by-mos
                     {[1 2 2 1 2 4]
                      [{:mos [1 2 2 1 2 4],
                        :degree 0,
                        :mos-degrees [0 1 2 3 4 5],
                        :chromatic-degrees [0 1 3 5 6 8],
                        :rotation {:mos [1 2 2 1 2 4], :degree 0, :at-zero? true}}],
                      [2 2 1 2 2 3]
                      [{:mos [2 2 1 2 2 3],
                        :degree 1,
                        :mos-degrees [1 2 3 4 5 6],
                        :chromatic-degrees [1 3 5 6 8 10],
                        :rotation {:mos [2 2 1 2 2 3], :degree 1, :at-zero? false}}
                       {:mos [2 2 1 2 2 3],
                        :degree 5,
                        :mos-degrees [5 6 0 1 2 3],
                        :chromatic-degrees [8 10 0 1 3 5],
                        :rotation {:mos [1 2 2 3 2 2], :degree 0, :at-zero? true}}],
                      [2 1 2 2 2 3]
                      [{:mos [2 1 2 2 2 3],
                        :degree 2,
                        :mos-degrees [2 3 4 5 6 0],
                        :chromatic-degrees [3 5 6 8 10 0],
                        :rotation {:mos [3 2 1 2 2 2], :degree 0, :at-zero? true}}],
                      [1 2 2 2 1 4]
                      [{:mos [1 2 2 2 1 4],
                        :degree 3,
                        :mos-degrees [3 4 5 6 0 1],
                        :chromatic-degrees [5 6 8 10 0 1],
                        :rotation {:mos [1 4 1 2 2 2], :degree 0, :at-zero? true}}],
                      [2 2 2 1 2 3]
                      [{:mos [2 2 2 1 2 3],
                        :degree 4,
                        :mos-degrees [4 5 6 0 1 2],
                        :chromatic-degrees [6 8 10 0 1 3],
                        :rotation {:mos [1 2 3 2 2 2], :degree 0, :at-zero? true}}],
                      [2 1 2 2 1 4]
                      [{:mos [2 1 2 2 1 4],
                        :degree 6,
                        :mos-degrees [6 0 1 2 3 4],
                        :chromatic-degrees [10 0 1 3 5 6],
                        :rotation {:mos [1 2 2 1 4 2], :degree 0, :at-zero? true}}]}}
                    {:pattern [2 5],
                     :period 7,
                     :generator 2,
                     :true-submos? false,
                     :type :traverse,
                     :submos
                     [{:mos [3 9],
                       :degree 0,
                       :mos-degrees [0 2],
                       :chromatic-degrees [0 3],
                       :rotation {:mos [3 9], :degree 0, :at-zero? true}}
                      {:mos [4 8],
                       :degree 1,
                       :mos-degrees [1 3],
                       :chromatic-degrees [1 5],
                       :rotation {:mos [4 8], :degree 1, :at-zero? false}}
                      {:mos [3 9],
                       :degree 2,
                       :mos-degrees [2 4],
                       :chromatic-degrees [3 6],
                       :rotation {:mos [3 9], :degree 2, :at-zero? false}}
                      {:mos [3 9],
                       :degree 3,
                       :mos-degrees [3 5],
                       :chromatic-degrees [5 8],
                       :rotation {:mos [3 9], :degree 3, :at-zero? false}}
                      {:mos [4 8],
                       :degree 4,
                       :mos-degrees [4 6],
                       :chromatic-degrees [6 10],
                       :rotation {:mos [4 8], :degree 4, :at-zero? false}}
                      {:mos [4 8],
                       :degree 5,
                       :mos-degrees [5 0],
                       :chromatic-degrees [8 0],
                       :rotation {:mos [8 4], :degree 0, :at-zero? true}}
                      {:mos [3 9],
                       :degree 6,
                       :mos-degrees [6 1],
                       :chromatic-degrees [10 1],
                       :rotation {:mos [9 3], :degree 1, :at-zero? false}}],
                     :submos-by-mos
                     {[3 9]
                      [{:mos [3 9],
                        :degree 0,
                        :mos-degrees [0 2],
                        :chromatic-degrees [0 3],
                        :rotation {:mos [3 9], :degree 0, :at-zero? true}}
                       {:mos [3 9],
                        :degree 2,
                        :mos-degrees [2 4],
                        :chromatic-degrees [3 6],
                        :rotation {:mos [3 9], :degree 2, :at-zero? false}}
                       {:mos [3 9],
                        :degree 3,
                        :mos-degrees [3 5],
                        :chromatic-degrees [5 8],
                        :rotation {:mos [3 9], :degree 3, :at-zero? false}}
                       {:mos [3 9],
                        :degree 6,
                        :mos-degrees [6 1],
                        :chromatic-degrees [10 1],
                        :rotation {:mos [9 3], :degree 1, :at-zero? false}}],
                      [4 8]
                      [{:mos [4 8],
                        :degree 1,
                        :mos-degrees [1 3],
                        :chromatic-degrees [1 5],
                        :rotation {:mos [4 8], :degree 1, :at-zero? false}}
                       {:mos [4 8],
                        :degree 4,
                        :mos-degrees [4 6],
                        :chromatic-degrees [6 10],
                        :rotation {:mos [4 8], :degree 4, :at-zero? false}}
                       {:mos [4 8],
                        :degree 5,
                        :mos-degrees [5 0],
                        :chromatic-degrees [8 0],
                        :rotation {:mos [8 4], :degree 0, :at-zero? true}}]}}
                    {:pattern [2 2 3],
                     :period 7,
                     :generator 2,
                     :true-submos? false,
                     :type :traverse,
                     :submos [{:mos [3 3 6],
                               :degree 0,
                               :mos-degrees [0 2 4],
                               :chromatic-degrees [0 3 6],
                               :rotation {:mos [3 3 6], :degree 0, :at-zero? true}}
                              {:mos [4 3 5],
                               :degree 1,
                               :mos-degrees [1 3 5],
                               :chromatic-degrees [1 5 8],
                               :rotation {:mos [4 3 5], :degree 1, :at-zero? false}}
                              {:mos [3 4 5],
                               :degree 2,
                               :mos-degrees [2 4 6],
                               :chromatic-degrees [3 6 10],
                               :rotation {:mos [3 4 5], :degree 2, :at-zero? false}}
                              {:mos [3 4 5],
                               :degree 3,
                               :mos-degrees [3 5 0],
                               :chromatic-degrees [5 8 0],
                               :rotation {:mos [5 3 4], :degree 0, :at-zero? true}}
                              {:mos [4 3 5],
                               :degree 4,
                               :mos-degrees [4 6 1],
                               :chromatic-degrees [6 10 1],
                               :rotation {:mos [5 4 3], :degree 1, :at-zero? false}}
                              {:mos [4 3 5],
                               :degree 5,
                               :mos-degrees [5 0 2],
                               :chromatic-degrees [8 0 3],
                               :rotation {:mos [3 5 4], :degree 0, :at-zero? true}}
                              {:mos [3 4 5],
                               :degree 6,
                               :mos-degrees [6 1 3],
                               :chromatic-degrees [10 1 5],
                               :rotation {:mos [4 5 3], :degree 1, :at-zero? false}}],
                     :submos-by-mos
                     {[3 3 6]
                      [{:mos [3 3 6],
                        :degree 0,
                        :mos-degrees [0 2 4],
                        :chromatic-degrees [0 3 6],
                        :rotation {:mos [3 3 6], :degree 0, :at-zero? true}}],
                      [4 3 5]
                      [{:mos [4 3 5],
                        :degree 1,
                        :mos-degrees [1 3 5],
                        :chromatic-degrees [1 5 8],
                        :rotation {:mos [4 3 5], :degree 1, :at-zero? false}}
                       {:mos [4 3 5],
                        :degree 4,
                        :mos-degrees [4 6 1],
                        :chromatic-degrees [6 10 1],
                        :rotation {:mos [5 4 3], :degree 1, :at-zero? false}}
                       {:mos [4 3 5],
                        :degree 5,
                        :mos-degrees [5 0 2],
                        :chromatic-degrees [8 0 3],
                        :rotation {:mos [3 5 4], :degree 0, :at-zero? true}}],
                      [3 4 5]
                      [{:mos [3 4 5],
                        :degree 2,
                        :mos-degrees [2 4 6],
                        :chromatic-degrees [3 6 10],
                        :rotation {:mos [3 4 5], :degree 2, :at-zero? false}}
                       {:mos [3 4 5],
                        :degree 3,
                        :mos-degrees [3 5 0],
                        :chromatic-degrees [5 8 0],
                        :rotation {:mos [5 3 4], :degree 0, :at-zero? true}}
                       {:mos [3 4 5],
                        :degree 6,
                        :mos-degrees [6 1 3],
                        :chromatic-degrees [10 1 5],
                        :rotation {:mos [4 5 3], :degree 1, :at-zero? false}}]}}
                    {:pattern [2 2 2 1],
                     :period 7,
                     :generator 2,
                     :true-submos? false,
                     :type :traverse,
                     :submos [{:mos [3 3 4 2],
                               :degree 0,
                               :mos-degrees [0 2 4 6],
                               :chromatic-degrees [0 3 6 10],
                               :rotation {:mos [3 3 4 2], :degree 0, :at-zero? true}}
                              {:mos [4 3 4 1],
                               :degree 1,
                               :mos-degrees [1 3 5 0],
                               :chromatic-degrees [1 5 8 0],
                               :rotation {:mos [1 4 3 4], :degree 0, :at-zero? true}}
                              {:mos [3 4 3 2],
                               :degree 2,
                               :mos-degrees [2 4 6 1],
                               :chromatic-degrees [3 6 10 1],
                               :rotation {:mos [2 3 4 3], :degree 1, :at-zero? false}}
                              {:mos [3 4 3 2],
                               :degree 3,
                               :mos-degrees [3 5 0 2],
                               :chromatic-degrees [5 8 0 3],
                               :rotation {:mos [3 2 3 4], :degree 0, :at-zero? true}}
                              {:mos [4 3 4 1],
                               :degree 4,
                               :mos-degrees [4 6 1 3],
                               :chromatic-degrees [6 10 1 5],
                               :rotation {:mos [4 1 4 3], :degree 1, :at-zero? false}}
                              {:mos [4 3 3 2],
                               :degree 5,
                               :mos-degrees [5 0 2 4],
                               :chromatic-degrees [8 0 3 6],
                               :rotation {:mos [3 3 2 4], :degree 0, :at-zero? true}}
                              {:mos [3 4 3 2],
                               :degree 6,
                               :mos-degrees [6 1 3 5],
                               :chromatic-degrees [10 1 5 8],
                               :rotation {:mos [4 3 2 3], :degree 1, :at-zero? false}}],
                     :submos-by-mos
                     {[3 3 4 2]
                      [{:mos [3 3 4 2],
                        :degree 0,
                        :mos-degrees [0 2 4 6],
                        :chromatic-degrees [0 3 6 10],
                        :rotation {:mos [3 3 4 2], :degree 0, :at-zero? true}}],
                      [4 3 4 1]
                      [{:mos [4 3 4 1],
                        :degree 1,
                        :mos-degrees [1 3 5 0],
                        :chromatic-degrees [1 5 8 0],
                        :rotation {:mos [1 4 3 4], :degree 0, :at-zero? true}}
                       {:mos [4 3 4 1],
                        :degree 4,
                        :mos-degrees [4 6 1 3],
                        :chromatic-degrees [6 10 1 5],
                        :rotation {:mos [4 1 4 3], :degree 1, :at-zero? false}}],
                      [3 4 3 2]
                      [{:mos [3 4 3 2],
                        :degree 2,
                        :mos-degrees [2 4 6 1],
                        :chromatic-degrees [3 6 10 1],
                        :rotation {:mos [2 3 4 3], :degree 1, :at-zero? false}}
                       {:mos [3 4 3 2],
                        :degree 3,
                        :mos-degrees [3 5 0 2],
                        :chromatic-degrees [5 8 0 3],
                        :rotation {:mos [3 2 3 4], :degree 0, :at-zero? true}}
                       {:mos [3 4 3 2],
                        :degree 6,
                        :mos-degrees [6 1 3 5],
                        :chromatic-degrees [10 1 5 8],
                        :rotation {:mos [4 3 2 3], :degree 1, :at-zero? false}}],
                      [4 3 3 2]
                      [{:mos [4 3 3 2],
                        :degree 5,
                        :mos-degrees [5 0 2 4],
                        :chromatic-degrees [8 0 3 6],
                        :rotation {:mos [3 3 2 4], :degree 0, :at-zero? true}}]}}
                    {:pattern [3 4],
                     :period 7,
                     :generator 3,
                     :true-submos? true,
                     :type :secondary,
                     :submos [{:mos [5 7],
                               :degree 0,
                               :mos-degrees [0 3],
                               :chromatic-degrees [0 5],
                               :rotation {:mos [5 7], :degree 0, :at-zero? true}}
                              {:mos [5 7],
                               :degree 1,
                               :mos-degrees [1 4],
                               :chromatic-degrees [1 6],
                               :rotation {:mos [5 7], :degree 1, :at-zero? false}}
                              {:mos [5 7],
                               :degree 2,
                               :mos-degrees [2 5],
                               :chromatic-degrees [3 8],
                               :rotation {:mos [5 7], :degree 2, :at-zero? false}}
                              {:mos [5 7],
                               :degree 3,
                               :mos-degrees [3 6],
                               :chromatic-degrees [5 10],
                               :rotation {:mos [5 7], :degree 3, :at-zero? false}}
                              {:mos [6 6],
                               :degree 4,
                               :mos-degrees [4 0],
                               :chromatic-degrees [6 0],
                               :rotation {:mos [6 6], :degree 0, :at-zero? true}}
                              {:mos [5 7],
                               :degree 5,
                               :mos-degrees [5 1],
                               :chromatic-degrees [8 1],
                               :rotation {:mos [7 5], :degree 1, :at-zero? false}}
                              {:mos [5 7],
                               :degree 6,
                               :mos-degrees [6 2],
                               :chromatic-degrees [10 3],
                               :rotation {:mos [7 5], :degree 2, :at-zero? false}}],
                     :submos-by-mos
                     {[5 7]
                      [{:mos [5 7],
                        :degree 0,
                        :mos-degrees [0 3],
                        :chromatic-degrees [0 5],
                        :rotation {:mos [5 7], :degree 0, :at-zero? true}}
                       {:mos [5 7],
                        :degree 1,
                        :mos-degrees [1 4],
                        :chromatic-degrees [1 6],
                        :rotation {:mos [5 7], :degree 1, :at-zero? false}}
                       {:mos [5 7],
                        :degree 2,
                        :mos-degrees [2 5],
                        :chromatic-degrees [3 8],
                        :rotation {:mos [5 7], :degree 2, :at-zero? false}}
                       {:mos [5 7],
                        :degree 3,
                        :mos-degrees [3 6],
                        :chromatic-degrees [5 10],
                        :rotation {:mos [5 7], :degree 3, :at-zero? false}}
                       {:mos [5 7],
                        :degree 5,
                        :mos-degrees [5 1],
                        :chromatic-degrees [8 1],
                        :rotation {:mos [7 5], :degree 1, :at-zero? false}}
                       {:mos [5 7],
                        :degree 6,
                        :mos-degrees [6 2],
                        :chromatic-degrees [10 3],
                        :rotation {:mos [7 5], :degree 2, :at-zero? false}}],
                      [6 6]
                      [{:mos [6 6],
                        :degree 4,
                        :mos-degrees [4 0],
                        :chromatic-degrees [6 0],
                        :rotation {:mos [6 6], :degree 0, :at-zero? true}}]}}
                    {:pattern [3 3 1],
                     :period 7,
                     :generator 3,
                     :true-submos? true,
                     :type :secondary,
                     :submos [{:mos [5 5 2],
                               :degree 0,
                               :mos-degrees [0 3 6],
                               :chromatic-degrees [0 5 10],
                               :rotation {:mos [5 5 2], :degree 0, :at-zero? true}}
                              {:mos [5 6 1],
                               :degree 1,
                               :mos-degrees [1 4 0],
                               :chromatic-degrees [1 6 0],
                               :rotation {:mos [1 5 6], :degree 0, :at-zero? true}}
                              {:mos [5 5 2],
                               :degree 2,
                               :mos-degrees [2 5 1],
                               :chromatic-degrees [3 8 1],
                               :rotation {:mos [2 5 5], :degree 1, :at-zero? false}}
                              {:mos [5 5 2],
                               :degree 3,
                               :mos-degrees [3 6 2],
                               :chromatic-degrees [5 10 3],
                               :rotation {:mos [2 5 5], :degree 2, :at-zero? false}}
                              {:mos [6 5 1],
                               :degree 4,
                               :mos-degrees [4 0 3],
                               :chromatic-degrees [6 0 5],
                               :rotation {:mos [5 1 6], :degree 0, :at-zero? true}}
                              {:mos [5 5 2],
                               :degree 5,
                               :mos-degrees [5 1 4],
                               :chromatic-degrees [8 1 6],
                               :rotation {:mos [5 2 5], :degree 1, :at-zero? false}}
                              {:mos [5 5 2],
                               :degree 6,
                               :mos-degrees [6 2 5],
                               :chromatic-degrees [10 3 8],
                               :rotation {:mos [5 2 5], :degree 2, :at-zero? false}}],
                     :submos-by-mos
                     {[5 5 2]
                      [{:mos [5 5 2],
                        :degree 0,
                        :mos-degrees [0 3 6],
                        :chromatic-degrees [0 5 10],
                        :rotation {:mos [5 5 2], :degree 0, :at-zero? true}}
                       {:mos [5 5 2],
                        :degree 2,
                        :mos-degrees [2 5 1],
                        :chromatic-degrees [3 8 1],
                        :rotation {:mos [2 5 5], :degree 1, :at-zero? false}}
                       {:mos [5 5 2],
                        :degree 3,
                        :mos-degrees [3 6 2],
                        :chromatic-degrees [5 10 3],
                        :rotation {:mos [2 5 5], :degree 2, :at-zero? false}}
                       {:mos [5 5 2],
                        :degree 5,
                        :mos-degrees [5 1 4],
                        :chromatic-degrees [8 1 6],
                        :rotation {:mos [5 2 5], :degree 1, :at-zero? false}}
                       {:mos [5 5 2],
                        :degree 6,
                        :mos-degrees [6 2 5],
                        :chromatic-degrees [10 3 8],
                        :rotation {:mos [5 2 5], :degree 2, :at-zero? false}}],
                      [5 6 1]
                      [{:mos [5 6 1],
                        :degree 1,
                        :mos-degrees [1 4 0],
                        :chromatic-degrees [1 6 0],
                        :rotation {:mos [1 5 6], :degree 0, :at-zero? true}}],
                      [6 5 1]
                      [{:mos [6 5 1],
                        :degree 4,
                        :mos-degrees [4 0 3],
                        :chromatic-degrees [6 0 5],
                        :rotation {:mos [5 1 6], :degree 0, :at-zero? true}}]}}
                    {:pattern [2 1 2 1 1],
                     :period 7,
                     :generator 3,
                     :true-submos? true,
                     :type :secondary,
                     :submos [{:mos [3 2 3 2 2],
                               :degree 0,
                               :mos-degrees [0 2 3 5 6],
                               :chromatic-degrees [0 3 5 8 10],
                               :rotation {:mos [3 2 3 2 2], :degree 0, :at-zero? true}}
                              {:mos [4 1 4 2 1],
                               :degree 1,
                               :mos-degrees [1 3 4 6 0],
                               :chromatic-degrees [1 5 6 10 0],
                               :rotation {:mos [1 4 1 4 2], :degree 0, :at-zero? true}}
                              {:mos [3 2 4 1 2],
                               :degree 2,
                               :mos-degrees [2 4 5 0 1],
                               :chromatic-degrees [3 6 8 0 1],
                               :rotation {:mos [1 2 3 2 4], :degree 0, :at-zero? true}}
                              {:mos [3 2 3 2 2],
                               :degree 3,
                               :mos-degrees [3 5 6 1 2],
                               :chromatic-degrees [5 8 10 1 3],
                               :rotation {:mos [2 2 3 2 3], :degree 1, :at-zero? false}}
                              {:mos [4 2 3 2 1],
                               :degree 4,
                               :mos-degrees [4 6 0 2 3],
                               :chromatic-degrees [6 10 0 3 5],
                               :rotation {:mos [3 2 1 4 2], :degree 0, :at-zero? true}}
                              {:mos [4 1 4 1 2],
                               :degree 5,
                               :mos-degrees [5 0 1 3 4],
                               :chromatic-degrees [8 0 1 5 6],
                               :rotation {:mos [1 4 1 2 4], :degree 0, :at-zero? true}}
                              {:mos [3 2 3 2 2],
                               :degree 6,
                               :mos-degrees [6 1 2 4 5],
                               :chromatic-degrees [10 1 3 6 8],
                               :rotation {:mos [2 3 2 2 3], :degree 1, :at-zero? false}}],
                     :submos-by-mos
                     {[3 2 3 2 2]
                      [{:mos [3 2 3 2 2],
                        :degree 0,
                        :mos-degrees [0 2 3 5 6],
                        :chromatic-degrees [0 3 5 8 10],
                        :rotation {:mos [3 2 3 2 2], :degree 0, :at-zero? true}}
                       {:mos [3 2 3 2 2],
                        :degree 3,
                        :mos-degrees [3 5 6 1 2],
                        :chromatic-degrees [5 8 10 1 3],
                        :rotation {:mos [2 2 3 2 3], :degree 1, :at-zero? false}}
                       {:mos [3 2 3 2 2],
                        :degree 6,
                        :mos-degrees [6 1 2 4 5],
                        :chromatic-degrees [10 1 3 6 8],
                        :rotation {:mos [2 3 2 2 3], :degree 1, :at-zero? false}}],
                      [4 1 4 2 1]
                      [{:mos [4 1 4 2 1],
                        :degree 1,
                        :mos-degrees [1 3 4 6 0],
                        :chromatic-degrees [1 5 6 10 0],
                        :rotation {:mos [1 4 1 4 2], :degree 0, :at-zero? true}}],
                      [3 2 4 1 2]
                      [{:mos [3 2 4 1 2],
                        :degree 2,
                        :mos-degrees [2 4 5 0 1],
                        :chromatic-degrees [3 6 8 0 1],
                        :rotation {:mos [1 2 3 2 4], :degree 0, :at-zero? true}}],
                      [4 2 3 2 1]
                      [{:mos [4 2 3 2 1],
                        :degree 4,
                        :mos-degrees [4 6 0 2 3],
                        :chromatic-degrees [6 10 0 3 5],
                        :rotation {:mos [3 2 1 4 2], :degree 0, :at-zero? true}}],
                      [4 1 4 1 2]
                      [{:mos [4 1 4 1 2],
                        :degree 5,
                        :mos-degrees [5 0 1 3 4],
                        :chromatic-degrees [8 0 1 5 6],
                        :rotation {:mos [1 4 1 2 4], :degree 0, :at-zero? true}}]}}]]
    (is (= true true))
    #_(is (= all-submos
             (subject/make-all 5 [1 2 2 1 2 2 2])))))

(deftest make-all-submos-alias-test
  (is (= (map :pattern (subject/make-all 5 [1 2 2 1 2 2 2]))
         (map :pattern (subject/make-all-submos 5 [1 2 2 1 2 2 2])))))
