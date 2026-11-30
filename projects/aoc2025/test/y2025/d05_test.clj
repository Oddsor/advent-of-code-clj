(ns y2025.d05-test
  (:require
    [y2025.d05 :as sut]
    [clojure.test :refer [deftest is]]))

(deftest parse-input-test
  (is (= {:fresh-ranges [[3 5] [10 14] [16 20] [12 18]]
          :ingredients [1 5 8 11 17 32]}
         (sut/parse-input sut/test-input))))

(deftest part-1-test
  (is (= 3 (sut/part-1 sut/test-input))))

(deftest part-2-test
  (is (= 14 (-> (sut/parse-input sut/test-input)
                :fresh-ranges
                sut/number-of-fresh-ids))))
