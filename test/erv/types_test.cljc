(ns erv.types-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.cps.core :as cps]
   [erv.edo.core :as edo]
   [erv.meru.recurrent-series :as recurrent]
   [erv.mos.core :as mos]
   [erv.mos.ratios :as mos-ratios]
   [erv.neji.core :as neji]
   [erv.scale.scl :as scl]
   [erv.types :as types]
   [erv.utils.exact :as exact.utils]
   [erv.utils.ratios :as ratios]
   [erv.utils.scale :as scale]
   #?(:clj [archive.scala :as scala])
   [malli.core :as m]))

(defn- valid?
  [schema value]
  (is (m/validate schema value)
      (pr-str (m/explain schema value))))

(defn- r
  [numerator denominator]
  #?(:clj (/ numerator denominator)
     :cljs (exact.utils/parse-ratio (str numerator "/" denominator))))

(deftest numeric-types-test
  (valid? types/Intish #?(:clj (bigint 1) :cljs (js/BigInt 1)))
  (valid? types/Ratio (r 3 2))
  (is (not (m/validate types/Ratio 1.5)))
  (valid? types/NumberLike (r 3 2))
  (valid? types/NumberLike 1.5))

(deftest cps-types-test
  (let [data (cps/make 2 [1 3 5 7])]
    (valid? types/CPSMeta (:meta data))
    (valid? types/CPSData data)
    (valid? types/ScaleData data)))

(deftest note-types-test
  (let [note (first (ratios/ratios->scale 2 [(r 1 1) (r 3 2)]))]
    (valid? types/Note note)
    (valid? types/Note (assoc note :label "P5"))
    (valid? types/Note (assoc note :lattice/config :virtual))
    (valid? types/Note (assoc note :lattice/config {:color [1 2 3]}))))

(deftest scale-data-types-test
  (let [parent-scale (ratios/ratios->scale 2 [(r 1 1) (r 5 4) (r 3 2) (r 15 8)])
        mos-data (first (mos/gen->scale-data-vec 3 2 {:max-len 2}))
        mos-internal-data (first (mos-ratios/gen->scale-data-vec 3 2 {:max-len 2}))]
    (testing "ratio scale data"
      (valid? types/ScaleData (ratios/ratios->scale-data 2 [(r 1 1) (r 3 2) (r 5 4)])))
    (testing "EDO scale data"
      (valid? types/ScaleData (edo/from-pattern [2 2 1 2 2 2 1])))
    (testing "tritriadic scale data"
      (valid? types/ScaleData (scale/tritriadic [6 7 9])))
    (testing "stacked subscale data"
      (valid? types/ScaleData (scale/scale->stacked-subscale
                               {:scale parent-scale
                                :gen 2
                                :offset 0
                                :size 40
                                :period 4})))
    (testing "cross-set scale data"
      (valid? types/ScaleData (scale/cross-set 2 [1 3] [1 5])))
    (testing "diamond scale data"
      (valid? types/ScaleData (scale/diamond 2 [1 3 5 7])))
    (testing "MOS scale data"
      (valid? types/ScaleData mos-data))
    (testing "MOS implementation scale data"
      (valid? types/ScaleData mos-internal-data))
    (testing "ratios->mos-data"
      (valid? types/ScaleData
              (mos-ratios/ratios->mos-data
               {:period (r 2 1)
                :ratios [(r 1 1) (r 3 2)]
                :gen (r 3 2)})))
    (testing "NEJI proxi-scale"
      (valid? types/ScaleData
              (neji/proxi-scale (edo/edo-ratios 5)
                                (ratios/ratios-sequence 5 10))))
    (testing "NEJI make"
      (valid? types/ScaleData (neji/make 5 5)))))

(deftest scl-types-test
  (let [minimal-input {:scale [{:bounded-ratio (r 1 1) :bounding-period (r 2 1)}
                               {:bounded-ratio (r 3 2) :bounding-period (r 2 1)}]}
        floating-input {:scale [{:bounded-ratio 1.0 :bounding-period 2.0}
                                {:bounded-ratio 1.5 :bounding-period 2.0}]}]
    (valid? types/SclInput minimal-input)
    (valid? types/SclInput floating-input)
    (valid? types/SclFile (scl/make-scl-file minimal-input))
    (is (not (m/validate types/SclInput
                         {:scale [{:bounded-ratio 1}]})))))

#?(:clj
   (deftest meru-recurrent-series-types-test
     (valid? types/MeruRecurrentSeriesData
             (recurrent/recurrent-series
              {:seed [1 1 1]
               :formula :meta-slendro}))))

#?(:clj
   (def ^:private sample-scl
     "! sample.scl
!
Sample scale
 2
!
 3/2
 2/1"))

#?(:clj
   (deftest archive-scale-data-types-test
     (testing "get-scale note shape"
       (let [scale (scala/get-scale sample-scl)]
         (is (seq scale))
         (valid? types/Note (first scale))))
     (testing "parse-file scale data"
       (valid? types/ScaleData (scala/parse-file sample-scl)))
     (testing "parse-files scale data"
       (with-redefs [scala/get-scl-files (constantly [sample-scl])]
         (let [scales (scala/parse-files)]
           (is (= 1 (count scales)))
           (valid? types/ScaleData (first scales)))))))
