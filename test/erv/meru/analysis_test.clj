(ns erv.meru.analysis-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.meru.analysis :as subject]
   [erv.utils.complex :refer [->Complex]]
   [erv.utils.conversions :refer [ratio->cents]]))

(defn- close-to?
  ([expected actual] (close-to? expected actual 1e-6))
  ([expected actual tolerance]
   (< (Math/abs (- (double expected) (double actual))) tolerance)))

(defn- complex-close?
  ([expected actual] (complex-close? expected actual 1e-6))
  ([expected actual tolerance]
   (and (close-to? (:re expected) (:re actual) tolerance)
        (close-to? (:im expected) (:im actual) tolerance))))

(defn- has-root?
  [roots expected]
  (boolean (some #(complex-close? expected %) roots)))

(deftest recurrence-polynomial-conversion-test
  (testing "recurrence->polynomial"
    (is (= [1.0 0.0 -1.0 -1.0]
           (subject/recurrence->polynomial {3 1, 2 1})))
    (is (= [1.0 -1.0 0.0 -1.0]
           (subject/recurrence->polynomial {1 1, 3 1}))))
  (testing "polynomial->recurrence"
    (is (= {2 1, 3 1}
           (#'subject/polynomial->recurrence [1 0 -1 -1])))
    (is (= {1 1, 3 1}
           (#'subject/polynomial->recurrence [1 -1 0 -1])))))

(deftest eval-poly-test
  (is (complex-close? (->Complex 8 0)
                      (#'subject/eval-poly [1 0 -1] (->Complex 3 0))))
  (is (complex-close? (->Complex 0 0)
                      (#'subject/eval-poly [1 0 1] (->Complex 0 1)))))

(deftest remove-at-test
  (is (= [0 2 3] (#'subject/remove-at [0 1 2 3] 1)))
  (is (= [0 1] (#'subject/remove-at [0 1 2] 2))))

(deftest find-roots-test
  (let [roots (#'subject/find-roots [1.0 0.0 -1.0])]
    (is (has-root? roots (->Complex -1 0)))
    (is (has-root? roots (->Complex 1 0))))
  (let [roots (#'subject/find-roots [1.0 0.0 1.0])]
    (is (has-root? roots (->Complex 0 1)))
    (is (has-root? roots (->Complex 0 -1)))))

(deftest find-roots-residual-check-test
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo
       #"Durand-Kerner did not converge.*numerical limitation"
       (#'subject/find-roots [1 0 -1] :iterations 0))))

(deftest repeated-characteristic-roots-test
  (let [message #"Repeated or numerically indistinguishable characteristic roots.*known limitation.*can be fixed"]
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         message
         (#'subject/find-roots [1 -2 1])))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         message
         (#'subject/roots->constants
          [(->Complex 1 0) (->Complex 1 0)]
          [1 1])))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         message
         (subject/analyze-sequence-contributions {1 2, 2 -1} [1 2 3])))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         message
         (subject/classify-convergence {1 2, 2 -1})))))

(deftest solve-complex-system-test
  (let [solution (#'subject/solve-complex-system
                  [[(->Complex 1 0) (->Complex 1 0)]
                   [(->Complex 1 0) (->Complex -1 0)]]
                  [(->Complex 3 0) (->Complex 1 0)])]
    (is (complex-close? (->Complex 2 0) (nth solution 0)))
    (is (complex-close? (->Complex 1 0) (nth solution 1)))))

(deftest roots->constants-test
  (let [constants (#'subject/roots->constants
                   [(->Complex 2 0) (->Complex 3 0)]
                   [1 1])]
    (is (complex-close? (->Complex 2 0) (nth constants 0)))
    (is (complex-close? (->Complex -1 0) (nth constants 1)))))

(deftest sort-roots-canonical-test
  (let [{:keys [roots constants]}
        (#'subject/sort-roots-canonical
         [(->Complex 1 0) (->Complex 2 0)]
         [(->Complex 10 0) (->Complex 20 0)])]
    (is (complex-close? (->Complex 2 0) (nth roots 0)))
    (is (complex-close? (->Complex 20 0) (nth constants 0))))
  (let [{:keys [roots constants]}
        (#'subject/sort-roots-canonical
         [(->Complex 2 0) (->Complex 0 2)]
         [(->Complex 1 0) (->Complex 2 0)])]
    (is (complex-close? (->Complex 0 2) (nth roots 0)))
    (is (complex-close? (->Complex 2 0) (nth constants 0)))))

(deftest cents-test
  (is (close-to? 1200.0 (#'subject/cents 2)))
  (is (close-to? 701.9550008653874 (#'subject/cents 3/2))))

(deftest compute-power-vectors-test
  (is (= [[1 0 0] [0 1 0] [0 0 1] [1 1 0] [0 1 1] [1 1 1]]
         (#'subject/compute-power-vectors [1 0 -1 -1] 5))))

(deftest classify-convergence-test
  (let [{:keys [forward backward]}
        (subject/classify-convergence {1 1.0, 2 1.0})]
    (testing "Fibonacci forward"
      (is (:converges? forward))
      (is (not (:oscillates? forward)))
      (is (close-to? 1.618033988749895 (:dominant-value forward))))
    (testing "Fibonacci backward"
      (is (not (:converges? backward)))
      (is (not (:oscillates? backward)))
      (is (close-to? -1.618033988749895 (:dominant-value backward)))))
  (let [{:keys [forward backward]}
        (subject/classify-convergence {2 -1.0})]
    (is (not (:converges? forward)))
    (is (:oscillates? forward))
    (is (not (:converges? backward)))
    (is (:oscillates? backward))))

(deftest get-convergence-test
  (is (close-to? 1.618033988749895
                 (subject/get-convergence {1 1.0, 2 1.0})))
  (is (nil? (subject/get-convergence {2 -1.0}))))

(deftest contribution-analysis-test
  (let [params {1 101, 2 -100}
        sequence [0 1 101 10101]
        linear (subject/analyze-sequence-contributions params sequence)
        exact (subject/exact-root-contributions params sequence)
        linear-step (nth linear 2)
        exact-step (nth exact 2)]
    (testing "linear approximation"
      (is (:valid? linear-step))
      (is (close-to? (ratio->cents 101) (:interval-cents linear-step)))
      (is (close-to? (ratio->cents 101/100) (:deviation-cents linear-step)))
      (is (= 0.0 (nth (:root-contribs linear-step) 0)))
      (is (close-to? (:deviation-cents exact-step)
                     (nth (:root-contribs linear-step) 1)
                     0.1)))
    (testing "exact leave-one-out contribution"
      (is (close-to? (ratio->cents 101) (:interval-cents exact-step)))
      (is (close-to? (ratio->cents 101/100) (:deviation-cents exact-step)))
      (is (close-to? 0.0 (nth (:root-contribs exact-step) 0)))
      (is (close-to? (:deviation-cents exact-step)
                     (nth (:root-contribs exact-step) 1))))))

(deftest summarise-test
  (let [analysis (subject/analyze-sequence-contributions {1 101, 2 -100}
                                                         [0 1 101 10101])
        summary (#'subject/summarise analysis {:decimals 2})]
    (is (= [0 1 2 3] (mapv :n summary)))
    (is (= 101 (:H_n (nth summary 2))))
    (is (close-to? 17.23 (:deviation-cents (nth summary 2)) 0.001))
    (is (close-to? 17.14 (nth (:root-contribs (nth summary 2)) 1) 0.001))))

(deftest summarise-exact-analysis-test
  (let [analysis (subject/exact-root-contributions {1 101, 2 -100}
                                                    [0 1 101 10101])
        summary (#'subject/summarise analysis {:decimals 2})]
    (is (true? (:valid? (nth summary 2))))
    (is (close-to? 17.23 (:deviation-cents (nth summary 2)) 0.001))))

(deftest filter-by-n-range-test
  (let [analysis [{:n 0} {:n 1} {:n 2}]]
    (is (= [{:n 1} {:n 2}]
           (vec (#'subject/filter-by-n-range analysis 1 2))))
    (is (= analysis (#'subject/filter-by-n-range analysis 1 nil)))))

(deftest find-2-term-sisters-test
  (is (= '({:N 5, :m 4, :A 1, :B 1, :recurrence {5 1, 1 1}}
           {:N 7, :m 4, :A 1, :B 2, :recurrence {7 1, 3 2}})
         (take 2 (subject/find-2-term-sisters [1 0 -1 -1] 20)))))

(deftest seed-feature-helpers-test
  (is (close-to? 5.0 (#'subject/euclidean-dist [0 0] [3 4])))
  (is (nil? (#'subject/seed->features {1 1, 2 1} [1 0] 3)))
  (let [features (#'subject/seed->features {1 1, 2 1} [1 1] 3)]
    (is (= 3 (count features)))
    (is (every? number? features)))
  (let [items [{:id 0 :features [0]}
               {:id 1 :features [1]}
               {:id 2 :features [10]}]
        selected (#'subject/farthest-point-sampling
                  items
                  (fn [a b] (Math/abs (- (first a) (first b))))
                  2)]
    (is (= [0 2] (mapv :id selected)))))

(deftest seed-selection-test
  (let [params {1 1, 2 1}
        pool [[1 1] [1 2] [2 1]]
        different (subject/find-different-seeds params [1 1] pool 3 2)
        diverse (subject/find-diverse-seeds params pool 3 2)]
    (is (= 2 (count different)))
    (is (= #{[1 2] [2 1]} (set different)))
    (is (= 2 (count diverse)))
    (is (= #{[1 1] [2 1]} (set diverse)))))
