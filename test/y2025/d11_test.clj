(ns y2025.d11-test
  (:require
    [y2025.d11 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest part-1-test
  (is (= 5 (sut/part-1 sut/test-input))))

(deftest part-2-test
  (is (= 2 (sut/part-2 sut/test-input-2))))
