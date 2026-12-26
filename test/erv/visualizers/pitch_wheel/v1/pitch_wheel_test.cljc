(ns erv.visualizers.pitch-wheel.v1.pitch-wheel-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.edo.core :as edo]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :refer [ratios->scale]]
   [erv.visualizers.played-notes :as played-notes]
   [erv.visualizers.pitch-wheel.v1.state :as state]
   #?(:clj [erv.visualizers.pitch-wheel.v1.pitch-wheel :as pitch-wheel])
   #?(:clj [quil.core :as q])))

(defn- r
  ([n] #?(:clj n :cljs (exact/->exact n)))
  ([n d] #?(:clj (/ n d)
            :cljs (exact/parse-ratio (str n "/" d)))))

(defn- close? [a b]
  #?(:clj (< (Math/abs (- a b)) 1e-9)
     :cljs (< (js/Math.abs (- a b)) 1e-9)))

(deftest ratio->radians-test
  (is (close? (/ #?(:clj Math/PI :cljs js/Math.PI) -2)
               (state/ratio->radians (r 1)))))

(deftest concat-scales-test
  (let [a {:bounded-ratio (r 1) :bounding-period (r 2)}
        b {:bounded-ratio (r 3 2) :bounding-period (r 2)}
        duplicate-b {:bounded-ratio (r 3 2) :bounding-period (r 2)
                     :color [255 0 0]}
        c {:bounded-ratio (r 2) :bounding-period (r 2)}]
    (is (= [a b c]
           (state/concat-scales [a b duplicate-b] [c])))))

(deftest concat-scales-mixed-ratios-test
  (testing "Sorts mixed native and exact ratios together"
    (let [scale (state/concat-scales
                 [{:bounded-ratio 1.0 :bounding-period 2 :scale-order 0}
                  {:bounded-ratio (r 5 4) :bounding-period 2 :scale-order 1}
                  {:bounded-ratio 1.5 :bounding-period 2 :scale-order 2}])]
      (is (= [1.0 (r 5 4) 1.5]
             (map :bounded-ratio scale)))))
  (testing "Deduplicates numerically equal native and exact ratios"
    (is (= 1 (count (state/concat-scales
                     [{:bounded-ratio 1.25 :bounding-period 2}
                      {:bounded-ratio (r 5 4) :bounding-period 2}]))))))

(deftest make-state-test
  (let [ratios [(r 1) (r 9 8) (r 5 4) (r 3 2)]
        added-notes [{:bounded-ratio (r 7 4) :color [255 0 0]}]
        result (state/make-state {:ratios ratios
                                  :period (r 2)
                                  :added-notes added-notes})]
    (is (= (r 2) (:period result)))
    (is (= 5 (count (:scale+added-notes result))))
    (is (= (count (:scale+added-notes result))
           (count (:note-angles result))))
    (is (= ["1" "9/8" "5/4" "3/2" "7/4"] (:note-labels result)))
    (is (= 5 (count (:interval-labels result))))
    (is (= 5 (count (:interval-angles result))))
    (is (close? 1200.0 (reduce + (:interval-cents result))))
    (is (= {} (:played-notes result)))
    (is (= :ratios (:text-type result)))
    (is (= 16 (:label-size result)))
    (is (= added-notes (:added-notes result)))
    (is (empty? (:arcs result)))
    (is (= 0 (:total-arcs result)))
    (is (some #(= (r 7 4) (:bounded-ratio %))
              (:scale+added-notes result)))))

(deftest make-state-from-scale-data-test
  (let [scale-data {:meta {:period (r 2)
                           :scl/name "test.scl"}
                    :scale (ratios->scale (r 2) [(r 1) (r 9 8) (r 3 2)])}
        result (state/make-state {:scale-data scale-data})]
    (is (= (r 2) (:period result)))
    (is (= 3 (count (:scale+added-notes result))))
    (is (= 3 (count (:note-angles result))))))

(deftest make-state-period-label-test
  (let [scale-data {:meta {:period (r 2)}
                    :scale [{:bounded-ratio (r 1) :bounding-period (r 2)}
                            {:bounded-ratio (r 3 2) :bounding-period (r 2)}
                            {:bounded-ratio (r 2) :bounding-period (r 2)}]}
        result (state/make-state {:scale-data scale-data})]
    (is (= ["1" "3/2" "1"] (:note-labels result)))))

(deftest make-state-native-period-label-test
  (let [result (state/make-state
                {:scale-data {:meta {:period 2}
                              :scale [{:bounded-ratio 1 :bounding-period 2}
                                      {:bounded-ratio 1.5 :bounding-period 2}
                                      {:bounded-ratio 2 :bounding-period 2}]}})]
    (is (= ["1" "1.5" "1"] (:note-labels result)))))

(deftest make-state-native-edo-labels-test
  (let [result (state/make-state
                {:scale-data (edo/from-pattern [2 2 1 2 2 2 1])})]
    (is (seq (:note-labels result)))
    (is (every? string? (:note-labels result)))))

(deftest native-edo-highlight-key-test
  (let [state-data (state/make-state
                    {:scale-data (edo/from-pattern [2 2 1 2 2 2 1])})
        ratio (:bounded-ratio (first (:scale+added-notes state-data)))
        highlighted (played-notes/add-played-ratio* state-data {:ratio ratio})]
    (is (contains? (:played-notes highlighted) ratio))))

(deftest make-state-cents-labels-test
  (let [result (state/make-state {:ratios [(r 1) (r 3 2)]
                                  :period (r 2)
                                  :text-type :cents
                                  :label-size 18})]
    (is (= :cents (:text-type result)))
    (is (= 18 (:label-size result)))
    (is (= ["0.00" "701.96"] (:note-labels result)))))

(deftest make-state-note-labels-test
  (let [scale-data {:meta {:period (r 2)}
                    :scale [{:bounded-ratio (r 1) :bounding-period (r 2)
                             :label "root"}
                            {:bounded-ratio (r 3 2) :bounding-period (r 2)
                             :label "fifth"}
                            {:bounded-ratio (r 2) :bounding-period (r 2)
                             :label "octave"}]}]
    (testing "Uses note labels from scale data"
      (is (= ["root" "fifth" "octave"]
             (:note-labels (state/make-state {:scale-data scale-data})))))
    (testing "Note labels override cents text-type"
      (is (= ["root" "fifth" "octave"]
             (:note-labels (state/make-state {:scale-data scale-data
                                               :text-type :cents}))))))
  (testing "Uses added note labels"
    (let [result (state/make-state {:ratios [(r 1) (r 3 2)]
                                    :period (r 2)
                                    :text-type :cents
                                    :added-notes [{:bounded-ratio (r 7 4)
                                                   :label "seventh"}]})]
      (is (= ["0.00" "701.96" "seventh"] (:note-labels result))))))

(deftest make-state-virtual-lines-test
  (let [ratios [(r 1) (r 3 2)]
        virtual-lines [{:bounded-ratio (r 5 4)
                        :bounding-period (r 2)}
                       {:bounded-ratio (r 7 4)
                        :bounding-period (r 2)}]
        base (state/make-state {:ratios ratios
                                :period (r 2)
                                :analyze-cs? true})
        result (state/make-state {:ratios ratios
                                  :period (r 2)
                                  :analyze-cs? true
                                  :virtual-lines virtual-lines})]
    (is (= virtual-lines (:virtual-lines result)))
    (is (= 2 (count (:virtual-line-angles result))))
    (is (= (state/ratio->radians (r 5 4) (r 2))
           (first (:virtual-line-angles result))))
    (is (= (:scale+added-notes base) (:scale+added-notes result)))
    (is (= (:note-angles base) (:note-angles result)))
    (is (= (:note-cents base) (:note-cents result)))
    (is (= (:note-labels base) (:note-labels result)))
    (is (= (:interval-cents base) (:interval-cents result)))
    (is (= (:interval-labels base) (:interval-labels result)))
    (is (= (:interval-angles base) (:interval-angles result)))
    (is (= (:arcs base) (:arcs result)))
    (is (= {} (:played-notes result)))))

(deftest make-state-colors-test
  (let [result (state/make-state {:ratios [(r 1) (r 3 2)]
                                  :period (r 2)
                                  :background-color [10 20 30]
                                  :line-color [4 5 6]})
        defaults (state/make-state {:ratios [(r 1)]
                                    :period (r 2)})]
    (is (= [10 20 30] (:background-color result)))
    (is (= [4 5 6] (:line-color result)))
    (is (= [0 0 0] (:background-color defaults)))
    (is (= [255 255 255] (:line-color defaults)))))

(deftest concat-scales-keeps-first-label-test
  (let [first-note {:bounded-ratio (r 3 2) :bounding-period (r 2)}
        duplicate {:bounded-ratio (r 3 2) :bounding-period (r 2)
                   :label "duplicate"}]
    (is (= [first-note]
           (state/concat-scales [first-note duplicate])))))

(deftest make-state-arcs-test
  (let [result (state/make-state {:ratios [(r 1) (r 9 8) (r 5 4) (r 3 2)]
                                  :period (r 2)
                                  :analyze-cs? true})]
    (is (seq (:arcs result)))
    (is (= (count (:arcs result)) (:total-arcs result)))
    (is (= 4 (:total-arcs result)))))

#?(:clj
   (deftest draw!-test
     (let [id ::draw-test
           sketch-options (atom nil)]
       (try
         (with-redefs [q/sketch (fn [& opts]
                                  (reset! sketch-options (apply hash-map opts))
                                  ::fake-applet)]
           (let [data-atom (pitch-wheel/draw!
                            {:id id
                             :scale-data {:meta {:period 2
                                                 :scl/name "test.scl"}
                                          :scale (ratios->scale 2 [1 9/8 5/4 3/2])}
                             :analyze-cs? true})]
             (is (instance? clojure.lang.Atom data-atom))
             (is (= (str "test.scl (" id ")")
                    (:title @sketch-options)))
             (is (= "pitch-wheel" (:host @sketch-options)))
             (is (= [600 600] (:size @sketch-options)))
             (is (= [:resizable] (:features @sketch-options)))
             (is (= ::fake-applet
                    (:applet (get @(var-get #'pitch-wheel/pitch-wheels) id))))
             (let [frame-rate (atom nil)]
               (with-redefs [q/frame-rate #(reset! frame-rate %)]
                 ((:setup @sketch-options)))
               (is (= 24 @frame-rate)))
             (is (seq (:arcs @data-atom)))))
         (finally
           (swap! (var-get #'pitch-wheel/pitch-wheels) dissoc id))))))

#?(:clj
   (deftest close-pitch-wheel-test
     (let [id ::close-pitch-wheel-test
           close-count (atom 0)
           close! #(swap! close-count inc)]
       (try
         (swap! (var-get #'pitch-wheel/pitch-wheels) assoc id {:close! close!})
         (is (nil? (pitch-wheel/close-pitch-wheel! id)))
         (is (= 1 @close-count))
         (is (nil? (get @(var-get #'pitch-wheel/pitch-wheels) id)))
         (pitch-wheel/close-pitch-wheel! id)
         (is (= 1 @close-count))
         (finally
           (swap! (var-get #'pitch-wheel/pitch-wheels) dissoc id))))))

#?(:clj
   (deftest wheel-geometry-test
     (let [wide (#'pitch-wheel/wheel-geometry 1000 600)
           square (#'pitch-wheel/wheel-geometry 800 800)]
       (is (close? 500 (:cx wide)))
       (is (close? 300 (:cy wide)))
       (is (close? 480 (:diam wide)))
       (is (close? 240 (:radius wide)))
       (is (close? 1 (:scale wide)))
       (is (close? 400 (:cx square)))
       (is (close? 400 (:cy square)))
       (is (close? 640 (:diam square)))
       (is (close? 320 (:radius square)))
       (is (close? (/ 4 3) (:scale square))))))

#?(:clj
   (deftest highlight-test
     (let [state-atom (atom (state/make-state {:ratios [1 9/8 5/4 3/2]
                                               :period 2}))
           _ (pitch-wheel/add-played-ratio
              state-atom
              {:ratio 3/2
               :group-id :note-a
               :color [255 0 0]})]
       (is (= {:ratio 3/2
               :group-id :note-a
               :color [255 0 0]
               :index 0}
              (first (get-in @state-atom [:played-notes 3/2]))))
       (pitch-wheel/remove-played-ratio state-atom
                                        {:ratio 3/2 :group-id :note-a})
       (is (empty? (get-in @state-atom [:played-notes 3/2])))
       (pitch-wheel/add-played-ratio state-atom
                                     {:ratio 3/2 :group-id :note-b})
       (pitch-wheel/remove-all-played-ratios state-atom)
       (is (= {} (:played-notes @state-atom))))))

#?(:clj
   (deftest draw!-preserves-state-test
     (let [id ::preserve-test
           sketch-options (atom nil)]
       (try
         (with-redefs [q/sketch (fn [& opts]
                                  (reset! sketch-options (apply hash-map opts))
                                  ::fake-applet)]
           (let [first-atom (pitch-wheel/draw!
                             {:id id
                              :ratios [1 9/8 5/4 3/2]
                              :period 2
                              :text-type :cents
                              :label-size 18})]
             (pitch-wheel/add-played-ratio first-atom
                                           {:ratio 3/2 :group-id :note-a})
             (let [second-atom (pitch-wheel/draw!
                                {:id id
                                 :ratios [1 9/8 5/4 3/2 5/3]
                                 :period 2})]
               (is (identical? first-atom second-atom))
               (is (= {:ratio 3/2 :group-id :note-a :index 0}
                      (first (get-in @second-atom [:played-notes 3/2]))))
               (is (= :cents (:text-type @second-atom)))
               (is (= 18 (:label-size @second-atom)))
               (is (some #(= 5/3 (:bounded-ratio %))
                         (:scale+added-notes @second-atom))))))
         (finally
           (swap! (var-get #'pitch-wheel/pitch-wheels) dissoc id))))))
