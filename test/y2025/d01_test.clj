(ns y2025.d01-test
  (:require
    [y2025.d01 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest positions-test
  (is (= [50 82 52 0 95 55 0 99 0 14 32]
         (sut/positions (sut/parse-input sut/test-data)))))

(deftest part-1-test
  (is (= 3 (sut/part-1 (sut/parse-input sut/test-data)))))

(deftest part-2-test
  (is (= 6 (sut/part-2 (sut/parse-input sut/test-data)))))
