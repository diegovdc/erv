(ns erv.visualizers.horogram.v1.horogram-test
  (:require [clojure.test :refer [deftest is]]
            [erv.visualizers.horogram.v1.horogram :as subject]
            [quil.core :as q]))

(deftest scale->intervals-data-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        intervals (#'subject/scale->intervals-data 2 scale)]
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
  (let [intervals (#'subject/add-interval-colors
                   [{:interval 3/2} {:interval 4/3}])
        result (#'subject/apply-cell-colors intervals {1 [255 0 0]})]
    (is (= [[0 140 255] [255 0 0]]
           (mapv :color result)))
    (is (= intervals (#'subject/apply-cell-colors intervals {})))))

(deftest set-cell-color-test
  (let [id ::set-cell-color-test
        data-atom (atom {:id id :cell-colors {}})]
    (try
      (swap! (var-get #'subject/horograms) assoc id {:data-atom data-atom})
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
        (swap! (var-get #'subject/horograms) dissoc id)))))


(defn- base-color-test-state
  [base-cell-colors]
  (atom (#'subject/horogram-state
         {:id ::base-color-test
          :scales [[{:bounded-ratio 1} {:bounded-ratio 3/2}]]
          :period 2
          :base-cell-colors base-cell-colors})))

(deftest default-color-helpers-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]]
    (is (= [255 135 60] (first subject/default-interval-colors)))
    (is (= [[0 140 255] [255 135 60]]
           (subject/scale->default-colors 2 scale)))
    (is (= [[0 140 255] [255 135 60]]
           (subject/scale->default-colors scale)))))

(deftest ls-patterns->base-colors-test
  (is (= [[[0 140 255] [255 135 60]]
          [[0 140 255] [0 140 255] [255 135 60]]]
         (subject/ls-patterns->base-colors
          {:Ls-patterns ["Ls" "LLs"]})))
  (is (= [[[255 0 0] [0 255 0]]]
         (subject/ls-patterns->base-colors
          {:L-color [255 0 0]
           :s-color [0 255 0]
           :Ls-patterns ["Ls"]})))
  (is (thrown? clojure.lang.ExceptionInfo
               (subject/ls-patterns->base-colors
                {:Ls-patterns ["Lx"]}))))

(deftest base-and-override-precedence-test
  (let [intervals (#'subject/add-interval-colors
                   [{:interval 3/2} {:interval 4/3}])
        result (-> intervals
                   (#'subject/apply-cell-colors [[255 0 0] nil])
                   (#'subject/apply-cell-colors {1 [0 255 0]}))]
    (is (= [[255 0 0] [0 255 0]]
           (mapv :color result)))))

(deftest partial-base-cell-colors-test
  (let [state (base-color-test-state [[[255 0 0]]])]
    (is (= [255 0 0] (subject/get-base-cell-color state 0 0)))
    (is (= [255 135 60] (subject/get-base-cell-color state 0 1)))
    (is (= [255 135 60] (subject/get-cell-color state 0 1)))))

(deftest base-cell-colors-test
  (let [state (base-color-test-state [[[255 0 0] [0 255 0]]])]
    (is (= [[[255 0 0] [0 255 0]]] (:base-cell-colors @state)))
    (is (= [255 0 0] (subject/get-base-cell-color state 0 0)))
    (is (= [255 0 0] (subject/get-cell-color state 0 0)))
    (subject/set-cell-color state 0 0 [0 0 255])
    (is (= [255 0 0] (subject/get-base-cell-color state 0 0)))
    (is (= [0 0 255] (subject/get-cell-color state 0 0)))
    (subject/set-cell-color state 0 0 nil)
    (is (= [255 0 0] (subject/get-cell-color state 0 0)))
    (subject/set-base-cell-colors state nil)
    (is (= [] (:base-cell-colors @state)))
    (is (= [0 140 255] (subject/get-base-cell-color state 0 0)))
    (is (= [0 140 255] (subject/get-cell-color state 0 0)))))

(deftest set-base-cell-colors-preserves-overrides-test
  (let [state (base-color-test-state [[[255 0 0] [0 255 0]]])]
    (subject/set-cell-color state 0 0 [0 0 255])
    (subject/set-base-cell-colors state [[[1 2 3] [4 5 6]]])
    (is (= [[[1 2 3] [4 5 6]]] (:base-cell-colors @state)))
    (is (= [1 2 3] (subject/get-base-cell-color state 0 0)))
    (is (= [0 0 255] (subject/get-cell-color state 0 0)))
    (is (= [4 5 6] (subject/get-base-cell-color state 0 1)))
    (subject/set-cell-color state 0 0 nil)
    (is (= [1 2 3] (subject/get-cell-color state 0 0)))))

(deftest base-cell-colors-update-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        new-scale [{:bounded-ratio 1} {:bounded-ratio 9/8} {:bounded-ratio 3/2}]
        state (#'subject/horogram-state
               {:scales [scale]
                :base-cell-colors [[[255 0 0] [0 255 0]]]})
        replaced (#'subject/horogram-state
                  {:scales [new-scale]})
        replaced-with-base (#'subject/horogram-state
                            {:scales [new-scale]
                             :base-cell-colors [[[1 2 3] [4 5 6] [7 8 9]]]})]
    (is (= [[[255 0 0] [0 255 0]]] (:base-cell-colors state)))
    (is (= [] (:base-cell-colors replaced)))
    (is (= 3 (count (get-in replaced [:rings 0 :intervals-data]))))
    (is (= [255 135 60] (subject/get-base-cell-color (atom replaced) 0 0)))
    (is (= [7 8 9] (subject/get-base-cell-color (atom replaced-with-base) 0 2)))))

(deftest draw-horogram-color-options-test
  (let [id ::draw-horogram-color-options-test
        scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]]
    (try
      (with-redefs [q/sketch (fn [& _] ::fake-applet)]
        (let [state (subject/draw-horogram
                     {:id id
                      :scales [scale]
                      :line-width 5
                      :base-cell-colors [[[255 0 0] [0 255 0]]]
                      :ring-border-colors {0 [255 255 0]}
                      :ring-label-outline-colors {0 [255 255 0]}})]
          (is (= [[[255 0 0] [0 255 0]]] (:base-cell-colors @state)))
          (is (= 5 (:line-width @state)))
          (is (= {0 [255 255 0]} (:ring-border-colors @state)))
          (is (= {0 [255 255 0]} (:ring-label-outline-colors @state)))
          (is (= [255 0 0] (subject/get-cell-color state 0 0)))))
      (finally
        (swap! (var-get #'subject/horograms) dissoc id)))))

(deftest ring-style-setters-test
  (let [id ::ring-style-setters-test
        data-atom (atom {:id id
                         :ring-border-colors {}
                         :ring-label-outline-colors {}})]
    (try
      (swap! (var-get #'subject/horograms) assoc id {:data-atom data-atom})
      (is (nil? (subject/set-ring-border-color data-atom 0 [255 255 0])))
      (is (= {0 [255 255 0]} (:ring-border-colors @data-atom)))
      (subject/set-ring-border-color data-atom 1 [0 255 0])
      (is (= {0 [255 255 0] 1 [0 255 0]} (:ring-border-colors @data-atom)))
      (subject/set-ring-border-color data-atom 0 nil)
      (is (= {1 [0 255 0]} (:ring-border-colors @data-atom)))
      (subject/set-ring-label-outline-color data-atom 0 [255 255 255])
      (is (= {0 [255 255 255]} (:ring-label-outline-colors @data-atom)))
      (is (= {1 [0 255 0]} (:ring-border-colors @data-atom)))
      (subject/set-ring-label-outline-color data-atom 0 nil)
      (is (= {} (:ring-label-outline-colors @data-atom)))
      (finally
        (swap! (var-get #'subject/horograms) dissoc id)))))

(deftest ring-style-defaults-test
  (is (= {} (:ring-border-colors (#'subject/horogram-state {}))))
  (is (= {} (:ring-label-outline-colors (#'subject/horogram-state {})))))

(deftest ring-border-drawing-test
  (let [segments (atom [])
        lines (atom [])
        intervals [{:interval 3/2 :start-angle 0 :end-angle 1}
                   {:interval 4/3 :start-angle 1 :end-angle 2}]]
    (with-redefs [subject/draw-segment (fn [& args] (swap! segments conj args))
                  subject/draw-segment-lines (fn [& args] (swap! lines conj args))]
      (#'subject/draw-ring-intervals 0 0 10 20 intervals nil nil
                                    [255 255 0] 5)
      (is (= 2 (count @segments)))
      (is (= 2 (count @lines)))
      (is (every? #(= [255 255 0] (nth % 5)) @lines))
      (is (every? #(= 5 (last %)) @lines)))))

(deftest draw-sector-fill-only-test
  (let [fills (atom [])
        strokes (atom [])
        no-strokes (atom 0)]
    (with-redefs [q/push-style (fn [] nil)
                  q/pop-style (fn [] nil)
                  q/fill (fn [& args] (swap! fills conj args))
                  q/stroke (fn [& args] (swap! strokes conj args))
                  q/no-stroke (fn [] (swap! no-strokes inc))
                  q/begin-shape (fn [] nil)
                  q/vertex (fn [& _] nil)
                  q/end-shape (fn [& _] nil)
                  q/cos (fn [x] (Math/cos x))
                  q/sin (fn [x] (Math/sin x))]
      (#'subject/draw-sector 0 0 10 20 0 1 [255 0 0])
      (is (= 1 @no-strokes))
      (is (empty? @strokes))
      (is (= [[255 0 0]] @fills)))))

(deftest default-ring-boundaries-use-ellipses-test
  (let [ellipses (atom [])
        current-weight (atom nil)
        line-caps (atom [])]
    (with-redefs [q/width (constantly 800)
                  q/height (constantly 800)
                  q/background (fn [& _] nil)
                  q/push-style (fn [] nil)
                  q/pop-style (fn [] nil)
                  q/fill (fn [& _] nil)
                  q/no-fill (fn [] nil)
                  q/no-stroke (fn [] nil)
                  q/stroke (fn [& _] nil)
                  q/stroke-weight (fn [w] (reset! current-weight w))
                  q/stroke-cap (fn [cap] (swap! line-caps conj cap))
                  q/ellipse (fn [_ _ w h]
                              (swap! ellipses conj [w h @current-weight]))
                  q/line (fn [& _] nil)
                  q/begin-shape (fn [] nil)
                  q/vertex (fn [& _] nil)
                  q/end-shape (fn [& _] nil)
                  q/cos (fn [x] (Math/cos x))
                  q/sin (fn [x] (Math/sin x))
                  q/text-size (fn [& _] nil)
                  q/text-align (fn [& _] nil)
                  q/text (fn [& _] nil)
                  q/point (fn [& _] nil)]
      (#'subject/draw
       (#'subject/horogram-state
        {:scales [[{:bounded-ratio 1} {:bounded-ratio 3/2}]]
         :line-width 5}))
      (is (= 2 (count @ellipses)))
      (is (every? #(= 5 (last %)) @ellipses))
      (is (= [:square :square] @line-caps)))))

(deftest ring-border-circle-test
  (let [ellipses (atom [])
        strokes (atom [])]
    (with-redefs [q/push-style (fn [] nil)
                  q/pop-style (fn [] nil)
                  q/no-fill (fn [] nil)
                  q/stroke (fn [& args] (swap! strokes conj args))
                  q/stroke-weight (fn [& _] nil)
                  q/ellipse (fn [& args] (swap! ellipses conj args))]
      (#'subject/draw-ring-border 100 100 10 20 [255 255 0])
      (is (= [[255 255 0]] @strokes))
      (is (= [[100 100 20 20] [100 100 40 40]] @ellipses)))))

(deftest ring-border-line-width-test
  (let [weights (atom [])]
    (with-redefs [q/push-style (fn [] nil)
                  q/pop-style (fn [] nil)
                  q/no-fill (fn [] nil)
                  q/stroke (fn [& _] nil)
                  q/stroke-weight (fn [w] (swap! weights conj w))
                  q/ellipse (fn [& _] nil)]
      (#'subject/draw-ring-border 100 100 10 20 [255 255 0])
      (#'subject/draw-ring-border 100 100 10 20 [255 255 0] 5)
      (is (= [1 5] @weights)))))

(deftest ring-label-outline-drawing-test
  (let [text-calls (atom [])
        fill-calls (atom [])]
    (with-redefs [q/text (fn [& args] (swap! text-calls conj args))
                  q/fill (fn [& args] (swap! fill-calls conj args))
                  q/text-size (fn [& _] nil)
                  q/text-align (fn [& _] nil)]
      (#'subject/draw-ring-labels 10 20 "7" [255 255 0])
      (is (= 9 (count @text-calls)))
      (is (= ["7" 10 20] (last @text-calls)))
      (is (= [255 255 0] (first @fill-calls)))
      (reset! text-calls [])
      (#'subject/draw-ring-labels 10 20 "7")
      (is (= 1 (count @text-calls)))
      (is (= ["7" 10 20] (first @text-calls))))))

(deftest click-callback-base-color-test
  (let [scale [{:bounded-ratio 1} {:bounded-ratio 3/2}]
        ring {:scale scale :scale-data scale :period 2}
        calls (atom [])
        callbacks {:rings [ring]
                   :base-cell-colors [[[255 0 0] [0 255 0]]]
                   :on-click #(swap! calls conj %)}]
    (#'subject/handle-click-at! callbacks 800 800 460 400 :left)
    (is (= {:color nil :index 0} (:note (first @calls))))))
(deftest add-interval-colors-test
  (let [intervals (#'subject/add-interval-colors
                   [{:interval 3/2}
                    {:interval 4/3}
                    {:interval 3/2}])]
    (is (= [[0 140 255] [255 135 60] [0 140 255]]
           (mapv :color intervals)))))

(deftest extra-interval-colors-test
  (let [intervals (#'subject/add-interval-colors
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

(deftest line-color-test
  (is (= [255 255 255]
         (:line-color (#'subject/horogram-state {}))))
  (is (= [0 0 0]
         (:line-color (#'subject/horogram-state
                       {:line-color [0 0 0]})))))

(deftest line-width-test
  (is (nil? (:line-width (#'subject/horogram-state {}))))
  (is (= 5 (:line-width (#'subject/horogram-state
                         {:line-width 5})))))

(deftest full-path-test
  (is (.isAbsolute
       (java.io.File. (#'subject/full-path "horogram-test.png")))))

(deftest close-horogram-test
  (let [id ::close-test
        close-count (atom 0)
        close! #(swap! close-count inc)
        data-atom (atom {:id id})]
    (try
      (swap! (var-get #'subject/horograms) assoc id {:data-atom data-atom
                                         :close! close!})
      (is (nil? (subject/close-horogram! data-atom)))
      (is (= 1 @close-count))
      (is (nil? (get @(var-get #'subject/horograms) id)))
      (subject/close-horogram! id)
      (is (= 1 @close-count))
      (finally
        (swap! (var-get #'subject/horograms) dissoc id)))))

(deftest close-default-horogram-test
  (let [count (atom 0)
        close! #(swap! count inc)
        id ::subject/horogram]
    (try
      (swap! (var-get #'subject/horograms) assoc id {:close! close!})
      (subject/close-horogram!)
      (is (= 1 @count))
      (finally
        (swap! (var-get #'subject/horograms) dissoc id)))))
