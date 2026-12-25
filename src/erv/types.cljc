(ns erv.types
  "Malli schemas for the data structures shared across erv.

  These schemas are intended to document and validate data passed between
  namespaces, including scale data used for SCL file generation."
  (:require
   [com.gfredericks.exact :as e]
   [malli.core :as m]
   [malli.util :as mu]))

#?(:cljs
   (defn- js-bigint?
     [x]
     (js* "typeof ~{} === 'bigint'" x)))

(def Intish
  "Integer values accepted on both runtimes.

  On the JVM this includes all Clojure integer types, including BigInt and
  BigInteger. In ClojureScript it includes native integers, exact integers,
  and JavaScript BigInt values."
  #?(:clj [:or :int [:fn integer?]]
     :cljs [:or :int [:fn e/integer?] [:fn js-bigint?]]))

(def Ratio
  "An exact integer or ratio, but not a floating-point number."
  #?(:clj [:or Intish ratio?]
     :cljs [:or Intish [:fn e/ratio?]]))

(def NumberLike
  "An exact ratio/integer or a native floating-point number."
  [:or Ratio :double])

(def Color
  "An RGB color vector used by visualizers."
  [:tuple :int :int :int])

(def LatticeConfig
  "Node visual configuration for the lattice visualizer."
  [:or
   [:= :default]
   [:= :virtual]
   [:map
    [:color {:optional true} Color]]])

(def MeruBaseData
  "Common fields returned by the Meru convergence helpers."
  [:map
   [:convergence-double [:maybe :double]]
   [:convergence-index :int]
   [:reached-convergence? :boolean]
   [:series [:vector Intish]]
   [:convergence-precision [:maybe :int]]
   [:convergence-double-with-precision [:maybe :double]]])

(def MeruRecurrentSeriesData
  "Return shape of `erv.meru.recurrent-series/recurrent-series`."
  (mu/merge MeruBaseData
            [:map
             [:seed [:sequential Intish]]
             [:preset-formula {:optional true} [:maybe :keyword]]
             [:convergence Ratio]]))

(def MeruDiagonalsData
  "Return shape of `erv.meru.diagonals/diagonals`."
  (mu/merge MeruBaseData
            [:map
             [:series-data [:vector
                            [:map
                             [:value Intish]
                             [:coords [:vector
                                       [:map
                                        [:x :int]
                                        [:y Intish]]]]
                             [:ratio-vs-previous {:optional true} [:maybe :double]]]]]
             [:triangle-seed {:optional true}
              [:maybe [:map [:left :int] [:right :int]]]]]))

(def ^:private scl-meta-fields
  [[:scl/name {:optional true} :string]
   [:scl/description {:optional true} :string]
   [:scl/footer {:optional true} :string]])

(defn make-scale-meta
  "Create a scale metadata schema with required `:period` and `:size` fields.

  `fields` are additional type-specific metadata entries."
  [fields]
  (into [:map
         [:period NumberLike]
         [:size :int]]
        (concat fields scl-meta-fields)))

(def ScaleMeta
  "Common scale metadata fields.

  Fields are optional because different scale producers include different
  subsets of metadata. Type-specific metadata is validated by the corresponding
  specialized schema, such as `CPSMeta`."
  (into [:map
         [:scale {:optional true} :keyword]
         [:period {:optional true} NumberLike]
         [:size {:optional true} :int]]
        scl-meta-fields))

(def CPSMeta
  "Metadata returned by `erv.cps.core/make`."
  (make-scale-meta
   [[:scale [:enum :cps]]
    [:cps/size :int]
    [:cps/factors [:sequential Intish]]
    [:cps/normalized-by NumberLike]
    [:cps/type :string]]))

(def Note
  "A note in a scale.

  `:bounded-ratio` and `:bounding-period` are the fields required by the scale
  and SCL helpers. `:ratio` and `:degree` are emitted by many producers but not
  all of them. `:label` is an optional preferred display string for visualizers."
  [:map
   [:bounded-ratio NumberLike]
   [:bounding-period NumberLike]
   [:ratio {:optional true} Ratio]
   [:degree {:optional true} :int]
   [:label {:optional true} :string]
   [:lattice/config {:optional true} LatticeConfig]])

(def CPSNote
  "A note produced by `erv.cps.core/make`."
  [:map
   [:ratio Ratio]
   [:bounded-ratio Ratio]
   [:bounding-period NumberLike]
   [:degree :int]
   [:set [:set Intish]]
   [:archi-set [:set :keyword]]
   [:label {:optional true} :string]
   [:lattice/config {:optional true} LatticeConfig]])

(def ScaleData
  "A scale-data map with metadata and a sequence of notes."
  [:map
   [:meta ScaleMeta]
   [:scale [:sequential Note]]])

(def CPSData
  "The return shape of `erv.cps.core/make`."
  [:map
   [:meta CPSMeta]
   [:scale [:sequential CPSNote]]])

(def SclNote
  "The minimum note shape accepted by the SCL helpers."
  [:map
   [:bounded-ratio NumberLike]
   [:bounding-period NumberLike]])

(def SclInput
  "The input accepted by `erv.scale.scl/make-scl-file`.

  `:meta` is optional; scale metadata is only needed for descriptions and file
  naming."
  [:map
   [:meta {:optional true} ScaleMeta]
   [:scale [:sequential SclNote]]])

(def SclFile
  "The return shape of `erv.scale.scl/make-scl-file`."
  [:map
   [:filename :string]
   [:content :string]])

(comment
  (require '[erv.cps.core :as cps]
           '[erv.scale.scl :as scl])
  (m/validate CPSData (cps/make 2 [1 3 5 7]))
  (m/validate SclFile (scl/make-scl-file {:scale [{:bounded-ratio 1}]})))
