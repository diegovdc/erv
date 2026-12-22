(ns erv.cps.utils-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.cps.core :as cps]
   [erv.cps.utils :as utils]))

(defn- hexany []
  (cps/make 2 [1 3 5 7]))

(deftest subcps-degrees-test
  (let [hexany (hexany)
        subcps (get (:subcps (cps/+subcps hexany 2 3))
                     "2)3 of 2)4 3.5.7")]
    (is (= [0 2 5] (utils/subcps-degrees hexany subcps)))))

(deftest degree->note-test
  (let [notes (utils/degree->note (hexany))]
    (is (= (set (range 6)) (set (keys notes))))
    (is (= #{7 5} (:set (get notes 0))))
    (is (= 0 (:degree (get notes 0))))))

(deftest set->degrees-test
  (is (= {#{7 5} 0
          #{1 5} 1
          #{7 3} 2
          #{1 3} 3
          #{7 1} 4
          #{3 5} 5}
         (utils/set->degrees (hexany)))))

(deftest degree->sets-test
  (is (= {0 #{#{7 5}}
          1 #{#{1 5}}
          2 #{#{7 3}}
          3 #{#{1 3}}
          4 #{#{7 1}}
          5 #{#{3 5}}}
         (utils/degree->sets (hexany)))))

(deftest harmonic-sets-test
  (let [hexany (hexany)]
    (testing "Harmonic chord sets for a degree"
      (is (= #{#{#{7 5} #{3 5} #{7 3}}
               #{#{7 5} #{3 5} #{1 5}}
               #{#{7 1} #{7 5} #{7 3}}
               #{#{7 1} #{7 5} #{1 5}}}
             (utils/harmonic-sets hexany 3 0))))
    (testing "Harmonic chord sets expressed as degrees"
      (is (= [[0 1 4] [0 1 5] [0 2 4] [0 2 5]]
             (utils/harmonic-set-degrees hexany 3 0))))))
