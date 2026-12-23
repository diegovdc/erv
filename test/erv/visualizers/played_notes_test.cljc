(ns erv.visualizers.played-notes-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.visualizers.played-notes :as played-notes]
   #?(:cljs [erv.utils.exact :as exact])))

(deftest native-ratio-highlight-test
  (testing "Non-integer native ratios are preserved as highlight keys"
    (let [data (played-notes/add-played-ratio*
                {:played-notes {}}
                {:ratio 1.5
                 :color [255 120 80]})]
      (is (contains? (:played-notes data) 1.5))
      (is (= 0 (get-in data [:played-notes 1.5 0 :index])))
      #?(:cljs
         (is (not (exact/exact? (first (keys (:played-notes data)))))))))
  (testing "Integer native ratios remain native keys"
    (let [data (played-notes/add-played-ratio*
                {:played-notes {}}
                {:ratio 2})]
      (is (contains? (:played-notes data) 2))
      #?(:cljs
         (is (not (exact/exact? (first (keys (:played-notes data)))))))))
  (testing "Native ratios can be removed with the same representation"
    (let [data (-> {:played-notes {}}
                   (played-notes/add-played-ratio*
                    {:ratio 1.5
                     :group-id :note-a})
                   (played-notes/remove-played-ratio*
                    {:ratio 1.5
                     :group-id :note-a}))]
      (is (empty? (get-in data [:played-notes 1.5]))))))
