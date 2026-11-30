(ns y2025.d06-test
  (:require
    [y2025.d06 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest part-1-test
  (is (= 4277556 (sut/part-1 sut/test-input))))

(deftest part-2-test
  (is (= 3263827 (sut/part-2 sut/test-input))))
