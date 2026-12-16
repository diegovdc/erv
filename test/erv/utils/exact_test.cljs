(ns erv.utils.exact-test
  (:require [clojure.test :refer [deftest is]]
            [erv.utils.exact :as subject]))

(deftest rationalize-test
  (is (= "809/500" (subject/exact->string (subject/rationalize 1.618))))
  (is (= "2" (subject/exact->string (subject/rationalize 2))))
  (is (= "-1/4" (subject/exact->string (subject/rationalize -0.25))))
  (is (= "1/10000000" (subject/exact->string (subject/rationalize 1e-7))))
  (is (= "1000000000000000000000"
         (subject/exact->string (subject/rationalize 1e21))))
  (is (= "81/50" (subject/exact->string (subject/rationalize 1.618 2))))
  (is (= "-81/50" (subject/exact->string (subject/rationalize -1.618 2))))
  (is (= "1/10000000" (subject/exact->string (subject/rationalize 1e-7 10))))
  (is (= "1000000000000000000000"
         (subject/exact->string (subject/rationalize 1e21 2)))))
