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
  #?(:clj (< (Math/abs (- a b)) 1e-9)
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
           wide (#'lattice/view-geometry 300 150 0 2 0 2)]
       (is (close? 50 (:cx small)))
       (is (close? 50 (:cy small)))
       (is (close? (* 0.7 (/ 100 3)) (:zoom small)))
       (is (close? (* 2 (:zoom small)) (:zoom large)))
       (is (close? 150 (:cx wide)))
       (is (close? 75 (:cy wide)))
       (is (close? (* 0.7 (/ 150 3)) (:zoom wide))))))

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
                             :lattice/config :virtual}]}})]
             (is (= {:color [1 2 3]}
                    (:lattice/config
                     (some #(when (= 3/2 (:ratio %)) %)
                           (:data @data-atom)))))
             (is (= :virtual
                    (:lattice/config
                     (some #(when (= 5/4 (:ratio %)) %)
                           (:data @data-atom)))))))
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
   (deftest node-style-test
     (is (#'lattice/virtual-node-style? {:virtual true}))
     (is (#'lattice/virtual-node-style? {:lattice/config :virtual}))
     (is (= [120 120 120] (#'lattice/node-color {:virtual true})))
     (is (= [1 2 3]
            (#'lattice/node-color {:lattice/config {:color [1 2 3]}})))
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
