(ns y2025.d08-test
  (:require
    [y2025.d08 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest part-1-test
  (is (= 40 (sut/part-1 10 sut/test-input))))

(deftest part-2-test
  (is (= 25272 (sut/part-2 sut/test-input))))
