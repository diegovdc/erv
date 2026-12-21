(ns erv.meru.recurrent-series-test
  (:require [clojure.test :refer [deftest is]]
            [erv.meru.recurrent-series :as subject]))

(deftest gen-recurrent-series-bigint-test
  (let [series (subject/gen-recurrent-series
                {:seed [1 1]
                 :params {1 10, 2 1}
                 :max-len 400})
        last-term (str (last series))]
    (is (re-matches #"\d+" last-term))
    (is (> (count last-term) 300))))
