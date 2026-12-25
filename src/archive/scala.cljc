(ns archive.scala
  "Parse the scala archive: https://huygens-fokker.org/docs/scalesdir.txt,
  https://huygens-fokker.org/scala/downloads.html, https://huygens-fokker.org/docs/scales.zip.
  SCL parsing works on both Clojure and ClojureScript; filesystem helpers are
  JVM-only."
  (:require #?(:clj [clojure.data.json :as json])
            #?(:clj [clojure.java.io :as io])
            [clojure.string :as str]
            [erv.scale.scl :as scl]))

(defn get-scl-files []
  #?(:clj
     (->> (file-seq (io/file "./src/archive/huygens-fokker-scala-archive"))
          (remove #(.isDirectory %))
          (map #(slurp (.getPath %))))
     :cljs
     (throw (js/Error.
             "Cannot read Scala archive files in ClojureScript; use parse-file on SCL text."))))

(def source "https://huygens-fokker.org/docs/scales.zip")

(defn get-title [scl]
  (scl/get-title scl))

(defn get-description [scl]
  (scl/get-description scl))
(comment
  (def test-scale "!
0A440Lucy06Tuned 1b4s RootKeyA = CC#DD#EFF#GG#ABbB
 12
!
 122.53517
 190.98593
 313.52110
 381.97187
 504.50703
 572.95780
 695.49297
 818.02813
 886.47890
 1009.01407
 1077.46483
 2/1")
   (get-title test-scale)
   (get-description test-scale))

;;;;;;;;;;;;;
;;; Parse
;;;;;;;;;;;;;

(defn parse-scale [scl]
  (scl/parse-scale scl))

(comment
  (parse-scale (slurp "/Users/diego/Music/tunings/SD-53_v.2_scala_files/5_Ambient tunings/lyamsy-octophone.scl"))
  (parse-file
   (slurp "/Users/diego/Music/tunings/tieminos-archive/diffracted_meta-slendro/diffracted-meta-slendro_no1.scl")))

(defn get-scale [scl]
  (scl/get-scale scl))

(comment (parse-scale test-scale))

(defn parse-file [scl]
  (let [{:keys [meta scale]} (scl/parse-scl scl)]
    {:meta {:scale :scala-archive
            :source source
            :size (:size meta)
            :filename (:scl/name meta)
            :description (:scl/description meta)}
     :scale scale}))
;;;;;;;;;;;
;;; Write
;;;;;;;;;;;

(defn keyword->camel [kw]
  (let [[head & rest*] (-> (name kw)
                           (str/split #"-"))]
    (apply str head (map str/capitalize rest*))))

(defn parse-files []
  (->> (get-scl-files)
       (remove nil?)
       (map parse-file)))

(defn write-archive-json [path]
  #?(:clj
     (->> (parse-files)
          (#(json/write-str % :key-fn keyword->camel))
          (spit path)
          ((constantly :done)))
     :cljs
     (throw (js/Error. "Cannot write Scala archive JSON in ClojureScript."))))

(defn write-archive-edn [path]
  #?(:clj
     (->> (parse-files)
          (pr-str)
          (spit path)
          ((constantly :done)))
     :cljs
     (throw (js/Error. "Cannot write Scala archive EDN in ClojureScript."))))

(comment
  (write-archive-json "src/archive/scala-archive.json")
  (write-archive-edn "src/archive/scala-archive.edn")
  (def archive (clojure.edn/read-string (slurp "src/archive/scala-archive.edn")))
  (->> archive
       (filter #(try (or (str/includes? (:filename (:meta %)) "persian")
                         (str/includes? (:description (:meta %)) "persian"))
                     (catch Exception _ nil)))))
