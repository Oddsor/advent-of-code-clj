(ns y2025.d03-test
  (:require
    [y2025.d03 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest part-1-test
  (is (= 357 (sut/part-1 sut/test-input))))

(deftest part-2-test
  (is (= 3121910778619 (sut/part-2 sut/test-input))))
