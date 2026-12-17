(ns erv.horogram.v1.core-test
  (:require [clojure.test :refer [deftest is]]
            [erv.horogram.v1.core :as subject]))

(deftest scale->intervals-data-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        intervals (subject/scale->intervals-data 2 scale)]
    (is (= [3/2 4/3] (mapv :interval intervals)))
    (is (= {:bounded-ratio 1} (:start-note (first intervals))))
    (is (= {:bounded-ratio 3/2} (:end-note (first intervals))))))

(deftest click-hit-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        ring {:scale scale
              :scale-data scale
              :period 2}
        layout {:cx 400 :cy 400 :ring-width 40}
        hit (#'subject/cell-hit ring layout 460 400)
        hit* (#'subject/cell-hit ring layout 340 400)]
    (is (= 0 (:ring-index (#'subject/ring-hit [ring] 800 800 400 350))))
    (is (nil? (#'subject/ring-hit [ring] 800 800 400 400)))
    (is (= 0 (:cell-index hit)))
    (is (= 1 (get-in hit [:interval :start-note :bounded-ratio])))
    (is (= 1 (:cell-index hit*)))
    (is (= 3/2 (get-in hit* [:interval :start-note :bounded-ratio])))))

(deftest ring-interval-cache-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        ring (#'subject/prepare-ring {:scale scale :period 2})
        state (#'subject/horogram-state {:scales [scale]})
        layout {:cx 400 :cy 400 :ring-width 40}]
    (is (= [3/2 4/3] (mapv :interval (:intervals-data ring))))
    (is (identical? ring (#'subject/prepare-ring ring)))
    (is (= [3/2 4/3] (mapv :interval (get-in state [:rings 0 :intervals-data]))))
    (with-redefs [subject/scale->intervals-data
                  (fn [& _]
                    (throw (ex-info "interval data should be cached" {})))]
      (is (= 0 (:cell-index (#'subject/cell-hit ring layout 460 400))))
      (is (= 1 (:cell-index (#'subject/cell-hit ring layout 340 400)))))))

(deftest click-callback-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        ring {:scale scale :scale-data scale :period 2}
        calls (atom [])
        callbacks {:rings [ring]
                   :on-click #(swap! calls conj [:left %])
                   :on-right-click #(swap! calls conj [:right %])}]
    (#'subject/handle-click-at! callbacks 800 800 460 400 :left)
    (#'subject/handle-click-at! callbacks 800 800 460 400 :right)
    (is (= [[:left {:index 0
                    :scale-data scale
                    :note {:color nil :index 0}
                    :cell-index 0}]
            [:right {:index 0
                     :scale-data scale}]]
           @calls))))

(deftest click-callback-color-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        ring {:scale scale :scale-data scale :period 2}
        calls (atom [])
        callbacks {:rings [ring]
                   :cell-colors {0 {1 [255 0 0]}}
                   :on-click #(swap! calls conj %)}]
    (#'subject/handle-click-at! callbacks 800 800 340 400 :left)
    (is (= {:index 0
            :scale-data scale
            :note {:color [255 0 0] :index 1}
            :cell-index 1}
           (first @calls)))))

(deftest cell-color-overrides-test
  (let [intervals (-> [{:interval 3/2} {:interval 4/3}]
                      subject/add-interval-colors)
        result (#'subject/apply-cell-colors intervals {1 [255 0 0]})]
    (is (= [[0 140 255] [255 0 0]]
           (mapv :color result)))
    (is (= intervals (#'subject/apply-cell-colors intervals {})))))

(deftest set-cell-color-test
  (let [id ::set-cell-color-test
        data-atom (atom {:id id :cell-colors {}})]
    (try
      (swap! subject/horograms assoc id {:data-atom data-atom})
      (is (= {:color [255 0 0] :index 1}
             (subject/set-cell-color data-atom 0 1 [255 0 0])))
      (is (= {0 {1 [255 0 0]}} (:cell-colors @data-atom)))
      (subject/set-cell-color data-atom 1 0 [0 255 0])
      (is (= {0 {1 [255 0 0]} 1 {0 [0 255 0]}} (:cell-colors @data-atom)))
      (is (= {:color nil :index 1}
             (subject/set-cell-color data-atom 0 1 nil)))
      (is (= {1 {0 [0 255 0]}} (:cell-colors @data-atom)))
      (subject/set-cell-color data-atom 1 0 nil)
      (is (= {} (:cell-colors @data-atom)))
      (is (= {} (:cell-colors (#'subject/horogram-state {}))))
      (finally
        (swap! subject/horograms dissoc id)))))

(deftest add-interval-colors-test
  (let [intervals (subject/add-interval-colors
                   [{:interval 3/2}
                    {:interval 4/3}
                    {:interval 3/2}])]
    (is (= [[0 140 255] [255 135 60] [0 140 255]]
           (mapv :color intervals)))))

(deftest extra-interval-colors-test
  (let [intervals (subject/add-interval-colors
                   [{:interval 5/4}
                    {:interval 4/3}
                    {:interval 3/2}])]
    (is (= 3 (count (set (map :color intervals)))))
    (is (not-any? #{[0 0 0]} (map :color intervals)))))

(deftest input-shapes-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        scale-data {:meta {:period 2} :scale scale}]
    (is (= [{:scale scale :scale-data scale :period 2}]
           (#'subject/normalize-rings {:scales [scale] :period 2})))
    (is (= [{:scale scale :scale-data scale-data :period 2}]
           (#'subject/normalize-rings {:scale-data [scale-data]})))))

(deftest horogram-title-test
  (is (= "horogram" (#'subject/horogram-title ::subject/horogram nil)))
  (is (= "my-id" (#'subject/horogram-title :my-id nil)))
  (is (= "Custom" (#'subject/horogram-title :my-id "Custom"))))

(deftest background-color-test
  (is (= [30 0 30]
         (:background-color (#'subject/horogram-state {}))))
  (is (= [0 0 0]
         (:background-color (#'subject/horogram-state
                             {:background-color [0 0 0]})))))

(deftest full-path-test
  (is (.isAbsolute
       (java.io.File. (#'subject/full-path "horogram-test.png")))))

(deftest close-horogram-test
  (let [id ::close-test
        close-count (atom 0)
        close! #(swap! close-count inc)
        data-atom (atom {:id id})]
    (try
      (swap! subject/horograms assoc id {:data-atom data-atom
                                         :close! close!})
      (is (nil? (subject/close-horogram! data-atom)))
      (is (= 1 @close-count))
      (is (nil? (get @subject/horograms id)))
      (subject/close-horogram! id)
      (is (= 1 @close-count))
      (finally
        (swap! subject/horograms dissoc id)))))

(deftest close-default-horogram-test
  (let [count (atom 0)
        close! #(swap! count inc)
        id ::subject/horogram]
    (try
      (swap! subject/horograms assoc id {:close! close!})
      (subject/close-horogram!)
      (is (= 1 @count))
      (finally
        (swap! subject/horograms dissoc id)))))
