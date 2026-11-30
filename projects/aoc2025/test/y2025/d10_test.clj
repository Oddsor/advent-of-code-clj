(ns y2025.d10-test
  (:require
    [y2025.d10 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest parse-input-test
  (is (= {:target [false true true false]
          :initial [false false false false]
          :wiring [[3] [1 3] [2] [2 3] [0 2] [0 1]]
          :joltage-requirement "{3,5,4,7}"}
         (first (sut/parse-input sut/test-input)))))

(deftest part-1-test
  (is (= 7 (reduce + (sut/shortest-presses sut/test-input)))))
