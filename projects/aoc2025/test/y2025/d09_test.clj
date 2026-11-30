(ns y2025.d09-test
  (:require
    [y2025.d09 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest part-1-test
  (is (= [50 (sut/->Point 11 1) (sut/->Point 2 5)]
         (sut/part-1 sut/test-input))))

(deftest part-2-test
  (is (= [24 (sut/->Point 9 7) (sut/->Point 2 5)]
         (sut/part-2-faster sut/test-input))))
