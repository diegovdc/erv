(ns erv.visualizers.lattice.v1.lattice-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [erv.lattice.v2 :as lattice-core]
   [erv.utils.exact :as exact]
   [erv.visualizers.played-notes :refer [add-played-ratio*
                                         remove-played-ratio*]]
   #?(:clj [erv.visualizers.lattice.v1.lattice :as lattice])
   #?(:clj [quil.core :as q])))

(defn- r
  ([n] #?(:clj n :cljs (exact/->exact n)))
  ([n d] #?(:clj (/ n d)
            :cljs (exact/parse-ratio (str n "/" d)))))

(defn- close? [a b]
  #?(:clj (< (Math/abs (double (- a b))) 1e-9)
     :cljs (< (js/Math.abs (- a b)) 1e-9)))

(deftest add-played-ratio*-test
  (is (= {:played-notes {(r 1) [{:ratio (r 1) :color "#112233" :index 0}
                                {:ratio (r 1) :color "#552233" :index 1}]
                         (r 3 2) [{:ratio (r 3 2) :color "#333333" :index 0}]}}
         (add-played-ratio*
          {:played-notes {(r 1) [{:ratio (r 1) :color "#112233" :index 0}]
                          (r 3 2) [{:ratio (r 3 2) :color "#333333" :index 0}]}}
          {:ratio (r 1) :color "#552233"})))
  (is (= {:played-notes {(r 1) [{:ratio (r 1) :color "#112233" :index 0}]
                         (r 3 2) [{:ratio (r 3 2) :color "#333333" :index 0}]
                         (r 7 4) [{:ratio (r 7 4) :color "#552233" :index 0}]}}
         (add-played-ratio*
          {:played-notes {(r 1) [{:ratio (r 1) :color "#112233" :index 0}]
                          (r 3 2) [{:ratio (r 3 2) :color "#333333" :index 0}]}}
          {:ratio (r 7 4) :color "#552233"}))))

(deftest remove-played-ratio*-test
  (testing "works a group-id"
    (is (= {:played-notes {(r 1) [{:ratio (r 1) :color "#112233" :index 0 :group-id 0}]
                           (r 3 2) [{:ratio (r 3 2) :color "#333333" :index 0 :group-id 0}]}}
           (remove-played-ratio*
            {:played-notes {(r 1) [{:ratio (r 1) :color "#112233" :index 0 :group-id 0}
                                   {:ratio (r 1) :color "#552233" :index 1 :group-id 1}]
                            (r 3 2) [{:ratio (r 3 2) :color "#333333" :index 0 :group-id 0}]}}
            {:ratio (r 1) :group-id 1}))))
  (testing "works without a group-id"
    (is (= {:played-notes {(r 1) []
                           (r 3 2) [{:ratio (r 3 2) :color "#333333" :index 0}]}}
           (remove-played-ratio*
            {:played-notes {(r 1) [{:ratio (r 1) :color "#112233" :index 0}]
                            (r 3 2) [{:ratio (r 3 2) :color "#333333" :index 0}]}}
            {:ratio (r 1)})))))

#?(:clj
   (deftest view-geometry-test
     (let [small (#'lattice/view-geometry 100 100 0 2 0 2)
           large (#'lattice/view-geometry 200 200 0 2 0 2)
           wide (#'lattice/view-geometry 300 150 0 2 0 2)
           shifted (#'lattice/view-geometry 100 100 20 22 20 22)
           padded (#'lattice/view-geometry 100 100 0 2 0 2 20)]
       (is (close? 50 (:cx small)))
       (is (close? 50 (:cy small)))
       (is (close? (/ (- 100 16) 3) (:zoom small)))
       (is (close? (/ (- 200 16) 3) (:zoom large)))
       (is (close? 150 (:cx wide)))
       (is (close? 75 (:cy wide)))
       (is (close? (/ (- 150 16) 3) (:zoom wide)))
       (is (close? (/ (- 100 16) 3) (:zoom shifted)))
       (is (close? (/ (- 100 40) 3) (:zoom padded))))))

#?(:clj
   (deftest extend-bounds-test
     (let [bounds {:min-x 0 :max-x 80 :min-y -80 :max-y 0}
           data [{:ratio 3/2 :coords {:x 80 :y 0} :label "P5"}
                 {:ratio 1 :coords {:x 0 :y -80} :label "root"}]
           extended (#'lattice/extend-bounds bounds data {3/2 14 1 4})]
       (is (= 96 (:max-x extended)))
       (is (close? -1.75 (:min-x extended)))
       (is (close? 1.75 (:max-y extended)))
       (is (close? -85.4 (:min-y extended))))))

#?(:clj
   (deftest extend-bounds-full-scale-test
     (let [ratios [1 8/7 6/5 48/35 8/5 12/7]
           result (lattice-core/ratios->lattice-data
                   lattice-core/base-coords ratios)
           data (:data result)
           label-widths (into {} (map (fn [node] [(:ratio node) 10]) data))
           bounds (#'lattice/extend-bounds
                   (select-keys result [:min-x :max-x :min-y :max-y])
                   data label-widths)]
       (is (close? -14.75 (:min-x bounds)))
       (is (close? 52 (:max-x bounds)))
       (is (close? -5.4 (:min-y bounds)))
       (is (close? 52.75 (:max-y bounds))))))

#?(:clj
   (deftest node-label-widths-test
     (with-redefs [q/text-size (constantly nil)
                   q/text-width (fn [s] (* 2 (count s)))]
       (let [data [{:ratio 3/2 :coords {:x 0 :y 0} :label "P5"}
                   {:ratio 5/4 :coords {:x 1 :y 0} :label "M3"
                    :virtual true}]]
         (is (= {3/2 4}
                (#'lattice/node-label-widths data (atom :ratios) 2 nil nil nil)))
         (is (= {3/2 4 5/4 4}
                (#'lattice/node-label-widths data (atom :ratios) 2 nil nil true)))))))

#?(:clj
   (deftest draw-lattice-test
     (let [id ::draw-lattice-test
           sketch-options (atom nil)]
       (try
         (with-redefs [q/sketch (fn [& opts]
                                  (reset! sketch-options (apply hash-map opts))
                                  ::fake-applet)]
           (let [data-atom (lattice/draw-lattice
                            {:id id
                             :ratios [3/2 9/8 2/1]})]
             (is (= "lattice-canvas" (:host @sketch-options)))
             (is (= (str "(" id ")") (:title @sketch-options)))
             (is (some #(= "3/2" (:label %)) (:data @data-atom)))
             (is (= ::fake-applet
                    (:applet (get @(var-get #'lattice/lattices) id))))))
         (finally
           (swap! (var-get #'lattice/lattices) dissoc id))))))

#?(:clj
   (deftest draw-lattice-note-labels-test
     (let [id ::draw-lattice-note-labels-test]
       (try
         (with-redefs [q/sketch (fn [& _] ::fake-applet)]
           (let [data-atom
                 (lattice/draw-lattice
                  {:id id
                   :scale-data
                   {:scale [{:bounded-ratio 3/2 :bounding-period 2
                             :label "fifth"}
                            {:bounded-ratio 5/4 :bounding-period 2
                             :label "third"}]}
                   :text-type :factors
                   :ratio->node-name {3/2 "V"}})]
             (is (some #(and (= 3/2 (:ratio %))
                             (= "V" (:label %)))
                       (:data @data-atom)))
             (is (some #(and (= 5/4 (:ratio %))
                             (= "third" (:label %)))
                       (:data @data-atom)))))
         (finally
           (swap! (var-get #'lattice/lattices) dissoc id))))))

#?(:clj
   (deftest draw-lattice-config-test
     (let [id ::draw-lattice-config-test]
       (try
         (with-redefs [q/sketch (fn [& _] ::fake-applet)]
           (let [data-atom
                 (lattice/draw-lattice
                  {:id id
                   :scale-data
                   {:scale [{:bounded-ratio 3/2 :bounding-period 2
                             :lattice/config {:color [1 2 3]}}
                            {:bounded-ratio 5/4 :bounding-period 2
                             :lattice/config :virtual}]}
                   :view-padding 20})]
             (is (= {:color [1 2 3]}
                    (:lattice/config
                     (some #(when (= 3/2 (:ratio %)) %)
                           (:data @data-atom)))))
             (is (= :virtual
                    (:lattice/config
                     (some #(when (= 5/4 (:ratio %)) %)
                           (:data @data-atom)))))
             (is (= 20 (:view-padding @data-atom)))))
         (finally
           (swap! (var-get #'lattice/lattices) dissoc id))))))

#?(:clj
   (deftest draw-lattice-virtual-nodes-test
     (let [id ::draw-lattice-virtual-nodes-test
           scale-data {:scale [{:bounded-ratio 5/4 :bounding-period 2}
                               {:bounded-ratio 9/8 :bounding-period 2}
                               {:bounded-ratio 2/1 :bounding-period 2}]}]
       (try
         (with-redefs [q/sketch (fn [& _] ::fake-applet)]
           (let [data-atom (lattice/draw-lattice
                            {:id id
                             :scale-data scale-data})]
             (is (some #(and (= 3/2 (:ratio %)) (:virtual %))
                       (:data @data-atom))))
           (let [data-atom (lattice/draw-lattice
                            {:id id
                             :scale-data scale-data
                             :virtual-nodes nil})]
             (is (not-any? :virtual (:data @data-atom))))
           (let [data-atom (lattice/draw-lattice
                            {:id id
                             :scale-data scale-data
                             :virtual-node-labels nil})]
             (is (nil? (:virtual-node-labels @data-atom)))))
         (finally
           (swap! (var-get #'lattice/lattices) dissoc id))))))

#?(:clj
   (defn- drawn-point-strokes
     [lattice-state]
     (let [current-stroke (atom nil)
           strokes (atom [])]
       (with-redefs [q/width (constantly 600)
                     q/height (constantly 600)
                     q/background (fn [& _])
                     q/translate (fn [& _])
                     q/scale (fn [& _])
                     q/stroke (fn [& args] (reset! current-stroke (vec args)))
                     q/fill (fn [& _])
                     q/stroke-weight (fn [& _])
                     q/line (fn [& _])
                     q/point (fn [& _] (swap! strokes conj @current-stroke))
                     q/ellipse (fn [& _])
                     q/no-fill (fn [])
                     q/text-size (fn [& _])
                     q/text-width (fn [& _] 0)
                     q/text (fn [& _])]
         (#'lattice/draw* (atom :ratios) (atom lattice-state))
         @strokes))))

#?(:clj
   (deftest draw-lattice-highlight-order-test
     (let [data-atom (with-redefs [q/sketch (fn [& _] ::fake-applet)]
                       (lattice/draw-lattice {:ratios [1 3/2]}))]
       (lattice/add-played-ratio data-atom {:ratio 1 :color [255 0 0]})
       (lattice/add-played-ratio data-atom {:ratio 3/2 :color [255 0 0]})
       (is (= [[255 255 255] [255 255 255]
               [255 0 0] [255 0 0]]
              (drawn-point-strokes @data-atom))))))

#?(:clj
   (deftest draw-lattice-colors-test
     (let [data-atom (with-redefs [q/sketch (fn [& _] ::fake-applet)]
                       (lattice/draw-lattice
                        {:ratios [1 3/2]
                         :background-color [10 20 30]
                         :line-color [4 5 6]}))]
       (is (= [10 20 30] (:background-color @data-atom)))
       (is (= [4 5 6] (:line-color @data-atom)))
       (is (= [[4 5 6] [4 5 6]]
              (drawn-point-strokes @data-atom))))))

#?(:clj
   (deftest node-style-test
     (is (#'lattice/virtual-node-style? {:virtual true}))
     (is (#'lattice/virtual-node-style? {:lattice/config :virtual}))
     (is (= [120 120 120] (#'lattice/node-color {:virtual true})))
     (is (= [1 2 3]
            (#'lattice/node-color {:lattice/config {:color [1 2 3]}})))
     (is (= [4 5 6] (#'lattice/node-color {} [4 5 6])))
     (is (= #{[0 0]}
            (#'lattice/virtual-coords
             [{:coords {:x 0 :y 0} :lattice/config :virtual}])))
     (is (true? (#'lattice/show-node-label? {:virtual true} true)))
     (is (not (#'lattice/show-node-label? {:virtual true} nil)))
     (is (true? (#'lattice/show-node-label? {} nil)))
     (is (= 4 (#'lattice/node-label-size {:virtual true})))
     (is (= 5 (#'lattice/node-label-size {})))
     (is (= @#'lattice/edge-stroke-weight
            @#'lattice/virtual-node-stroke-weight))))

#?(:clj
   (deftest close-lattice-test
     (let [id ::close-lattice-test
           close-count (atom 0)
           close! #(swap! close-count inc)]
       (try
         (swap! (var-get #'lattice/lattices) assoc id {:close! close!})
         (is (nil? (lattice/close-lattice! id)))
         (is (= 1 @close-count))
         (is (nil? (get @(var-get #'lattice/lattices) id)))
         (lattice/close-lattice! id)
         (is (= 1 @close-count))
         (finally
           (swap! (var-get #'lattice/lattices) dissoc id))))))

#?(:clj
   (deftest set-view-padding!-test
     (let [state (atom {:view-padding 8})]
       (is (nil? (lattice/set-view-padding! state 20)))
       (is (= 20 (:view-padding @state)))
       (lattice/set-view-padding! state nil)
       (is (= 8 (:view-padding @state)))
       (lattice/set-view-padding! state -5)
       (is (= 0 (:view-padding @state))))))

#?(:clj
   (deftest update-ratios!-preserves-coords-test
     (let [coords (assoc lattice-core/base-coords
                         5 {:x 13 :y -11})
           lattice-data (assoc (lattice-core/ratios->lattice-data
                                coords
                                [5/4]
                                :period 2)
                               :coords coords
                               :custom-edges #{}
                               :period 2
                               :played-notes {}
                               :ratio->node-name nil
                               :text-type :ratios)
           data-atom (atom lattice-data)]
       (lattice/update-ratios! data-atom [5/4])
       (is (= {:x 13 :y -11}
              (->> (:data @data-atom)
                   (some #(when (= 5/4 (:ratio %)) %))
                   :coords))))))
