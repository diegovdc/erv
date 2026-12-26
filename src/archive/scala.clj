(ns archive.scala
  "Parse the scala archive: https://huygens-fokker.org/docs/scalesdir.txt,
  https://huygens-fokker.org/scala/downloads.html, https://huygens-fokker.org/docs/scales.zip.
  JVM-only archive tooling."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [erv.scale.scl :as scl])
  (:import
   [java.security MessageDigest]
   [java.nio.charset StandardCharsets]
   [java.io FileInputStream]
   [java.security DigestInputStream]))

(defn get-scl-files []
  (->> (file-seq (io/file "./src/archive/huygens-fokker-scala-archive"))
       (remove #(.isDirectory %))
       (map #(slurp (.getPath %)))))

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

(defn- bytes->hex [^bytes bs]
  (let [sb (StringBuilder.)]
    (doseq [b bs]
      (.append sb (format "%02x" (bit-and b 0xff))))
    (.toString sb)))

(defn sha-256 [^String s]
  (let [md (MessageDigest/getInstance "SHA-256")]
    (bytes->hex (.digest md (.getBytes s StandardCharsets/UTF_8)))))

(defn parse-file [scl]
  (let [scale (get-scale scl)]
    {:meta {:id (sha-256 scl)
            :scale :scala-archive
            :source source
            :size (count scale)
            :filename (get-title scl)
            :description (get-description scl)
            :content scl}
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
  (->> (parse-files)
       (#(json/write-str % :key-fn keyword->camel))
       (spit path)
       ((constantly :done))))

(defn write-archive-edn [path]
  (->> (parse-files)
       (pr-str)
       (spit path)
       ((constantly :done))))

(comment
  (write-archive-json "src/archive/scala-archive.json")
  (write-archive-edn "src/archive/scala-archive.edn")
  (def archive (clojure.edn/read-string (slurp "src/archive/scala-archive.edn")))
  (->> archive
       (filter #(try (or (str/includes? (:filename (:meta %)) "persian")
                         (str/includes? (:description (:meta %)) "persian"))
                     (catch Exception _ nil))))

  (->> archive
       (filter #(-> % :meta :filename))
       (mapv (fn [{:keys [meta scale]}]
               (let [rational-scale? (every? #(or (= 1 (:bounded-ratio %))
                                                  (rational? (:bounded-ratio %)))
                                             scale)]
                 (-> meta (dissoc :source :content)
                     (assoc :rational? rational-scale?)))))
       (spit "resources/data-sets/scala-archive-directory.edn"))

  (->> archive
       (filter #(-> % :meta :filename)))
  (doseq [{:keys [meta] :as data} (filter #(-> % :meta :filename)
                                          archive)]
    (let [filename (format "resources/data-sets/scala-archive/%s.edn"
                           (:id meta))]
      (io/make-parents filename)
      (spit filename data))))
