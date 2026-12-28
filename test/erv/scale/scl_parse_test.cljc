(ns erv.scale.scl-parse-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [clojure.string :as str]
   [erv.scale.scl :as scl]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]))

(defn- r
  [numerator denominator]
  #?(:clj (/ numerator denominator)
     :cljs (exact/parse-ratio (str numerator "/" denominator))))

(def sample-scl
  "! sample.scl
!
Sample scale
 3
!
 3/2 fifth
 700.0 cents
 2/1
")

(def secor-scl
  "! xen05-secor-2.scl
!
Secor No. 2
 12
!
 104.6
 194.9
 308.6
 398.8
 503.4
 602.7
 696.6
 806.6
 896.8
 1006.8
 1100.7
 1200.0
!
! George Secor
! The Trouble with Equal Temperaments
! Xenharmonikon 5 (1976)
!
! [info]
! source = Xenharmonikon
! whole_number = 5
")

(def footer-only-scl
  "! bottom.scl
!
 2
!
 3/2
 2/1
!
! Footer line one
! Footer line two
")

(def both-scl
  "! both.scl
!
Top description
 2
!
 3/2
 2/1
!
! Footer line
")

(def blank-header-scl
  "! blank.scl
!

 2
!
 3/2
 2/1
!
! Footer line
")

(def inline-comments-scl
  "! inline.scl
!
Inline comments
 2
!
 3/2 ! fifth
 2/1 ! octave
")

(def malformed-scl
  "! malformed.scl
!
Malformed scale
 3
!
 176//125 ! bad
 3/2 ! fifth
 2/1 ! octave
!
! Footer line one
! Footer line two
This is un-commented prose after the notes
")

(def cents-period-scl
  "! cents-period.scl
!
Cents period
 2
!
 600.0
 1200.0
")

(def prose-scl
  "! prose.scl
!
Prose scale
 2
!
 3/2 ! fifth
 2/1 ! octave
!
! Footer line
This is un-commented prose after the notes
")

(defn- thrown-error
  [f]
  (try
    (f)
    nil
    (catch #?(:clj Exception :cljs :default) e
      e)))

(deftest get-title-description-test
  (is (= "sample.scl" (scl/get-title sample-scl)))
  (is (= "Sample scale" (scl/get-description sample-scl))))

(deftest footer-description-test
  (is (= "xen05-secor-2.scl" (scl/get-title secor-scl)))
  (is (= (str "Secor No. 2\n"
              "George Secor\n"
              "The Trouble with Equal Temperaments\n"
              "Xenharmonikon 5 (1976)\n"
              "[info]\n"
              "source = Xenharmonikon\n"
              "whole_number = 5")
         (scl/get-description secor-scl)))
  (is (= (str "Secor No. 2\n"
              "George Secor\n"
              "The Trouble with Equal Temperaments\n"
              "Xenharmonikon 5 (1976)\n"
              "[info]\n"
              "source = Xenharmonikon\n"
              "whole_number = 5")
         (get-in (scl/parse-scl secor-scl) [:meta :scl/description]))))

(deftest description-composition-test
  (is (= "Footer line one\nFooter line two"
         (scl/get-description footer-only-scl)))
  (is (= "Footer line one\nFooter line two"
         (get-in (scl/parse-scl footer-only-scl)
                 [:meta :scl/description])))
  (is (= "Top description\nFooter line"
         (scl/get-description both-scl)))
  (is (= "Footer line"
         (scl/get-description blank-header-scl)))
  (is (nil? (scl/get-description
             "! no-header.scl\n!\n 2\n!\n 3/2\n 2/1"))))

(deftest inline-pitch-comments-test
  (is (= [(r 3 2) (r 2 1)]
         (scl/parse-scale inline-comments-scl)))
  (is (= "Inline comments" (scl/get-description inline-comments-scl))))

(deftest malformed-pitch-test
  (let [error (thrown-error #(scl/parse-scale malformed-scl))]
    (is (some? error))
    (is (= "176//125" (:token (ex-data error))))
    (is (str/includes? (:line (ex-data error)) "176//125"))
    (is (str/includes? (str error) "176//125")))
  (is (= "Malformed scale\nFooter line one\nFooter line two"
         (scl/get-description malformed-scl))))

(deftest trailing-prose-test
  (is (= [(r 3 2) (r 2 1)]
         (scl/parse-scale prose-scl)))
  (is (= "Prose scale\nFooter line"
         (scl/get-description prose-scl))))

(deftest parse-scale-test
  (is (= [(r 3 2) 700.0 (r 2 1)]
         (scl/parse-scale sample-scl))))

(deftest get-scale-test
  (let [period (r 2 1)]
    (is (= [{:bounded-ratio 1 :bounding-period period}
            {:bounded-ratio (r 3 2) :bounding-period period}
            {:bounded-ratio (conv/cents->ratio 700.0)
             :bounding-period period}]
           (scl/get-scale sample-scl)))))

(deftest cents-period-test
  (let [period (conv/cents->ratio 1200.0)]
    (is (= [{:bounded-ratio 1 :bounding-period period}
            {:bounded-ratio (conv/cents->ratio 600.0)
             :bounding-period period}]
           (scl/get-scale cents-period-scl)))
    (is (= period
           (-> (scl/parse-scl cents-period-scl)
               :scale
               last
               :bounding-period)))))

(deftest parse-scl-test
  (let [period (r 2 1)]
    (is (= {:meta {:size 3
                   :scl/name "sample.scl"
                   :scl/description "Sample scale"}
            :scale [{:bounded-ratio 1 :bounding-period period}
                    {:bounded-ratio (r 3 2) :bounding-period period}
                    {:bounded-ratio (conv/cents->ratio 700.0)
                     :bounding-period period}]}
           (scl/parse-scl sample-scl)))))
