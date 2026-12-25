(ns erv.lattice.v2-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.lattice.v2 :refer [base-coords custom-connection? gen-coords
                           ratios->lattice-data]]
   [erv.utils.exact :as exact.utils]))

(deftest gen-coords-test
  (let [coords (gen-coords 2 40 [2 3 5 7])]
    (is (= 5 (count coords)))
    (is (= {:x 0 :y 0} (coords 1)))
    (is (= {:x 0 :y 0} (coords 2)))
    (is (= {:x 40 :y 0} (coords 3)))
    (is (= {:x 0 :y -40} (coords 5)))
    (is (number? (:x (coords 7))))
    (is (number? (:y (coords 7))))))

(deftest ratios->lattice-data-test
  (let [expected '{:period "2",
           :min-x 0,
           :max-x 80,
           :min-y 0,
           :max-y 0,
           :data
           ({:ratio "3/2",
             :numerator "3",
             :denominator "2",
             :numer-factors ["3"],
             :denom-factors ["2"],
             :coords {:x 40, :y 0}}
            {:ratio "9/8",
             :numerator "9",
             :denominator "8",
             :numer-factors ["3" "3"],
             :denom-factors ["2" "2" "2"],
             :coords {:x 80, :y 0}}
            {:ratio "2",
             :numerator "2",
             :denominator "1",
             :numer-factors ["2"],
             :denom-factors [],
             :coords {:x 0, :y 0}}),
           :edges (({:x 40, :y 0} {:x 0, :y 0}) ({:x 40, :y 0} {:x 80, :y 0}))}
        parsed (->> "3/2 9/8 2/1"
                    exact.utils/parse-ratios
                    (ratios->lattice-data base-coords)
                    exact.utils/make-readable)]
    (is (= expected parsed))
    (testing "Accepts ratio strings"
      (is (= expected
             (->> ["3/2" "9/8" "2/1"]
                  (ratios->lattice-data base-coords)
                  exact.utils/make-readable))))))

(deftest virtual-nodes-test
  (let [ratios (exact.utils/parse-ratios "5/4 9/8 2/1")
        result (ratios->lattice-data base-coords ratios)
        virtual-ratio (exact.utils/parse-ratio "3/2")]
    (is (some #(and (= virtual-ratio (:ratio %)) (:virtual %))
              (:data result)))
    (is (every? #(= 1 (:diff (meta %))) (:edges result)))
    (is (not-any? :virtual
                  (:data (ratios->lattice-data base-coords ratios
                                               :virtual-nodes false))))))

(deftest custom-connection-test
  (let [[r1 r2] (exact.utils/parse-ratios "3/2 2/1")]
    (is (nil? (custom-connection? 2 {:ratio r1} {:ratio r2} #{})))
    (is (custom-connection? 2 {:ratio r1} {:ratio r2} #{r1}))))
