(ns erv.scale.scl-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [clojure.string :as str]
   [erv.scale.scl :as scl]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]))

(deftest format-ratio-test
  (testing "Keeps exact fractions within the SCL limits"
    (is (= "15/14" (scl/format-ratio (exact/parse-ratio "15/14"))))
    (is (= "2/1" (scl/format-ratio (exact/parse-ratio "2/1")))))
  (testing "Converts fractions outside the SCL limits to cents"
    (is (= (str (conv/ratio->cents (exact/parse-ratio "1000000/999999")))
           (scl/format-ratio (exact/parse-ratio "1000000/999999"))))
    (is (= (str (conv/ratio->cents (exact/parse-ratio "999999/1000000")))
           (scl/format-ratio (exact/parse-ratio "999999/1000000")))))
  (testing "Whole-number cents still contain a decimal point"
    (is (= "24000.0" (scl/format-ratio (exact/parse-ratio "1048576/1")))))
  (testing "Native floating-point ratios remain cents"
    (is (= (str (conv/ratio->cents 1.5))
           (scl/format-ratio 1.5)))))

(deftest make-scl-file-format-test
  (testing "Replaces the implicit 1/1 with the period and sorts mixed ratios"
    (let [scale-data {:scale [{:bounded-ratio (exact/parse-ratio "1/1")
                              :bounding-period 2}
                             {:bounded-ratio (exact/parse-ratio "5/4")
                              :bounding-period 2}
                             {:bounded-ratio 1.5 :bounding-period 2}]}
          content (:content (scl/make-scl-file scale-data))]
      (is (str/includes? content "\n5/4\n701.9550008653874\n2/1\n"))
      (is (not (str/includes? content "\n1/1\n")))))
  (testing "Replaces exact 1/1 with an exact period"
    (let [period (exact/parse-ratio "2/1")
          scale-data {:scale [{:bounded-ratio (exact/parse-ratio "1/1")
                               :bounding-period period}
                              {:bounded-ratio (exact/parse-ratio "15/14")
                               :bounding-period period}]}
          content (:content (scl/make-scl-file scale-data))]
      (is (str/includes? content "\n15/14\n2/1\n"))
      (is (not (str/includes? content "\n1/1\n"))))))
