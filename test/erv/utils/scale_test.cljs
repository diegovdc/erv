(ns erv.utils.scale-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [com.gfredericks.exact :as e]
   [erv.cps.core :as cps]
   [erv.edo.core :as edo]
   [erv.utils.exact :as exact.utils]
   [erv.utils.ratios :refer [ratios->scale]]
   [erv.utils.scale :refer [+cents +degree +degrees
                            cross-set dedupe-scale degree-stack diamond
                            find-subset-degrees get-degrees
                            ji-intervals->scale
                            proportional-chords proportional-difference
                            rotate-scale scale->stacked-subscale
                            scale-intervals scale-steps->degrees tritriadic]]))

(deftest degree-stack-test
  (is (= [0 4 8]
         (map :edo/degree
              (degree-stack {:scale (:scale (edo/from-pattern (repeat 12 1)))
                             :gen 4
                             :offset 0}))))
  (testing "Will make an ordered list with the degrees from the stack"
    (is (= [0 7 2 9 4 11 6 1 8 3 10 5]
           (map :edo/degree
                (degree-stack {:scale (:scale (edo/from-pattern (repeat 12 1)))
                               :gen 7
                               :offset 0}))))))

(deftest scale-intervals-test
  (is (= ["5/4" "6/5" "4/3"]
         (->> "1 5/4 3/2"
              exact.utils/parse-ratios
              ratios->scale
              scale-intervals
              exact.utils/make-readable))))

(deftest scale-intervals-native-period-test
  (testing "CPS exact ratios with a native period"
    (is (= 6 (count (scale-intervals (:scale (cps/make 2 [1 3 5 7])))))))
  (testing "Native EDO ratios"
    (is (= 7 (count (scale-intervals
                     (:scale (edo/from-pattern [2 2 1 2 2 2 1]))))))))

(deftest scale-note-helpers-test
  (let [scale (-> "1 3/2"
                  exact.utils/parse-ratios
                  ratios->scale)]
    (is (= [0 1] (map :degree (+degree scale))))
    (is (= [0 1] (map :degree (:scale (+degrees {:scale scale})))))
    (is (= 0 (:cents (first (+cents scale)))))
    (is (< 700 (:cents (second (+cents scale))) 702))))

(deftest tritriadic-test
  (testing "Can make a tritriadic scale (Tritriad69)"
    (is (= {:meta {:scale :tritriadic
                   :triad-ratios ["1" "7/6" "3/2"]}
            :scale [{:ratio "9/8"
                     :bounded-ratio "9/8"
                     :bounding-period "2"}
                    {:ratio "81/64"
                     :bounded-ratio "81/64"
                     :bounding-period "2"}
                    {:ratio "21/16"
                     :bounded-ratio "21/16"
                     :bounding-period "2"}
                    {:ratio "3/2"
                     :bounded-ratio "3/2"
                     :bounding-period "2"}
                    {:ratio "27/16"
                     :bounded-ratio "27/16"
                     :bounding-period "2"}
                    {:ratio "7/4"
                     :bounded-ratio "7/4"
                     :bounding-period "2"}
                    {:ratio "63/32"
                     :bounded-ratio "63/32"
                     :bounding-period "2"}]}
           (->> "1 7/6 3/2"
                exact.utils/parse-ratios
                tritriadic
                exact.utils/make-readable)))))

(deftest scale->stacked-subscale-test
  (is (= {:meta {:scale :stacked-subscale
                 :period 4
                 :intervals ["3/2" "4/3" "3/2" "4/3"]
                 :parent-scale [{:ratio "1"
                                 :bounded-ratio "1"
                                 :bounding-period "4"}
                                {:ratio "3/2"
                                 :bounded-ratio "3/2"
                                 :bounding-period "4"}
                                {:ratio "2"
                                 :bounded-ratio "2"
                                 :bounding-period "4"}
                                {:ratio "3"
                                 :bounded-ratio "3"
                                 :bounding-period "4"}]
                 :gen 2
                 :starting-offset 0}
          :scale [{:ratio "1"
                   :bounded-ratio "1"
                   :bounding-period "4"}
                  {:ratio "3/2"
                   :bounded-ratio "3/2"
                   :bounding-period "4"}
                  {:ratio "2"
                   :bounded-ratio "2"
                   :bounding-period "4"}
                  {:ratio "3"
                   :bounded-ratio "3"
                   :bounding-period "4"}]}
         (-> (scale->stacked-subscale {:scale (ratios->scale (exact.utils/parse-ratios "1 5/4 3/2 15/8"))
                                       :gen 2
                                       :offset 0
                                       :size 40
                                       :period 4})
             exact.utils/make-readable))))

(deftest dedupe-scale-test
  (is (= [{:bounded-ratio 1}
          {:bounded-ratio "5/4"}
          {:bounded-ratio "3/2"}]
         (dedupe-scale [{:bounded-ratio 1}
                        {:bounded-ratio "5/4"}
                        {:bounded-ratio "3/2"}
                        {:bounded-ratio "3/2"}]))))

(deftest rotate-scale-test
  (testing "Rotates the scale and leaves a trace of the original degree and ratio"
    (is (= [{:ratio "1",
             :bounded-ratio "1",
             :bounding-period "2",
             :rotated-scale/original-degree 1,
             :rotated-scale/original-ratio "5/4"}
            {:ratio "6/5",
             :bounded-ratio "6/5",
             :bounding-period "2",
             :rotated-scale/original-degree 2,
             :rotated-scale/original-ratio "3/2"}
            {:ratio "8/5",
             :bounded-ratio "8/5",
             :bounding-period "2",
             :rotated-scale/original-degree 0,
             :rotated-scale/original-ratio "1"}]
           (-> "1 5/4 3/2"
               exact.utils/parse-ratios
               ratios->scale
               (->> (rotate-scale 1))
               exact.utils/make-readable)))))

(deftest rotate-scale-native-test
  (let [scale (:scale (edo/from-pattern [2 2 1 2 2 2 1]))
        rotated (rotate-scale 1 scale)]
    (is (= (count scale) (count rotated)))
    (is (every? #(and (number? %) (<= 1 % 2))
                (map :bounded-ratio rotated)))))

(deftest cross-set-test
  (is (= {:meta
          {:scale :cross-set,
           :sets [[1 3 9] ["1" "5" "25"] ["1" "7" "49"]],
           :size 27,
           :period 2},
          :scale
          [{:ratio "1", :bounded-ratio "1", :bounding-period "2"}
           {:ratio "525/512", :bounded-ratio "525/512", :bounding-period "2"}
           {:ratio "2205/2048", :bounded-ratio "2205/2048", :bounding-period "2"}
           {:ratio "35/32", :bounded-ratio "35/32", :bounding-period "2"}
           {:ratio "9/8", :bounded-ratio "9/8", :bounding-period "2"}
           {:ratio "147/128", :bounded-ratio "147/128", :bounding-period "2"}
           {:ratio "75/64", :bounded-ratio "75/64", :bounding-period "2"}
           {:ratio "1225/1024", :bounded-ratio "1225/1024", :bounding-period "2"}
           {:ratio "315/256", :bounded-ratio "315/256", :bounding-period "2"}
           {:ratio "5/4", :bounded-ratio "5/4", :bounding-period "2"}
           {:ratio "21/16", :bounded-ratio "21/16", :bounding-period "2"}
           {:ratio "11025/8192", :bounded-ratio "11025/8192", :bounding-period "2"}
           {:ratio "175/128", :bounded-ratio "175/128", :bounding-period "2"}
           {:ratio "45/32", :bounded-ratio "45/32", :bounding-period "2"}
           {:ratio "735/512", :bounded-ratio "735/512", :bounding-period "2"}
           {:ratio "3/2", :bounded-ratio "3/2", :bounding-period "2"}
           {:ratio "49/32", :bounded-ratio "49/32", :bounding-period "2"}
           {:ratio "1575/1024", :bounded-ratio "1575/1024", :bounding-period "2"}
           {:ratio "25/16", :bounded-ratio "25/16", :bounding-period "2"}
           {:ratio "105/64", :bounded-ratio "105/64", :bounding-period "2"}
           {:ratio "441/256", :bounded-ratio "441/256", :bounding-period "2"}
           {:ratio "7/4", :bounded-ratio "7/4", :bounding-period "2"}
           {:ratio "225/128", :bounded-ratio "225/128", :bounding-period "2"}
           {:ratio "3675/2048", :bounded-ratio "3675/2048", :bounding-period "2"}
           {:ratio "15/8", :bounded-ratio "15/8", :bounding-period "2"}
           {:ratio "245/128", :bounded-ratio "245/128", :bounding-period "2"}
           {:ratio "63/32", :bounded-ratio "63/32", :bounding-period "2"}]}
         (-> (cross-set 2
                        [1 3 9] ;; suports ordinary vectors and vectors of `exact` numbers
                        (map exact.utils/->exact [1 5 25])
                        (map exact.utils/->exact [1 7 49]))
             exact.utils/make-readable))))

(deftest find-subset-degrees-test
  (is (= '({:degrees (0 2 4), :matched 1, :subscale/matched-ratios ("1" "5/4" "3/2")}
           {:degrees (3 5 0), :matched 1, :subscale/matched-ratios ("1" "5/4" "3/2")}
           {:degrees (4 6 1), :matched 1, :subscale/matched-ratios ("1" "5/4" "3/2")})
         (-> (find-subset-degrees
              {:scale (ratios->scale (exact.utils/parse-ratios "1 9/8 5/4 4/3 3/2 5/3 15/8"))
               :subset-ratios (exact.utils/parse-ratios "1 5/4 3/2")})
             exact.utils/make-readable))))

(deftest get-degrees-test
  (is (= '({:ratio "1", :bounded-ratio "1", :bounding-period "2"}
           {:ratio "5/4", :bounded-ratio "5/4", :bounding-period "2"}
           {:ratio "3/2", :bounded-ratio "3/2", :bounding-period "2"})
         (-> "1 9/8 5/4 4/3 3/2 5/3 15/8"
             (exact.utils/parse-ratios)
             (ratios->scale)
             (get-degrees [0 2 4])
             exact.utils/make-readable))))

(deftest scale-steps->degrees-test
  (is (= [0 2 4 5 7 9 11 12]
         (scale-steps->degrees [2 2 1 2 2 2 1] false))))

(deftest diamond-test
  (testing "A `diamond` is a special case of `cross-set`"
    (is (= (map :bounded-ratio (:scale (diamond 2 [1 3 5 7 9])))
           (map :bounded-ratio (:scale (cross-set 2
                                                  [1 3 5 7 9]
                                                  (map #(e// (exact.utils/->exact %))
                                                       [1 3 5 7 9]))))))))

(deftest proportional-difference-test
  (is (= e/ONE
         (proportional-difference (exact.utils/parse-ratios "1 5/4 3/2"))))
  (is (= nil
         (proportional-difference (exact.utils/parse-ratios "1 9/8 3/2")))))

(deftest proportional-chords-test
  (is (= {:by-notes {"1" [["1" "9/8" "5/4"] ["1" "5/4" "3/2"] ["5/4" "3/2" "7/4"]]},
          :by-degrees {"1" [[0 1 2] [0 2 3] [2 3 4]]}}
         (->> "1 3 5 7 9"
              exact.utils/parse-ratios
              ratios->scale
              (proportional-chords 3)
              exact.utils/make-readable))))

(deftest ji-intervals->scale-test
  (is (= '({:ratio "1", :bounded-ratio "1", :bounding-period "2"}
           {:ratio "5/4", :bounded-ratio "5/4", :bounding-period "2"}
           {:ratio "3/2", :bounded-ratio "3/2", :bounding-period "2"})
         (->> "1 3 5"
              exact.utils/parse-ratios
              ratios->scale
              scale-intervals
              ji-intervals->scale
              exact.utils/make-readable))))
