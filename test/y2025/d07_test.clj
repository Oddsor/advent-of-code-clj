(ns y2025.d07-test
  (:require
    [y2025.d07 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest part-1-test
  (is (= 21 (sut/part-1 sut/test-input))))

(deftest part-2-test
  (is (= 40 (sut/part-2 sut/test-input))))
