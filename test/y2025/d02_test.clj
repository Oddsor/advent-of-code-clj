(ns y2025.d02-test
  (:require
    [y2025.d02 :as sut]
    [clojure.test :refer [deftest is testing]]))

(deftest part-1-test
  (doseq [predicate [sut/two-repetitions? sut/two-repetitions-re?]]
    (testing (str predicate)
      (is (= 1227775554
             (sut/sum-all-invalid-numbers predicate (sut/get-numeric-sequence sut/test-input)))))))

(deftest part-2-test
  (doseq [predicate [sut/repeating-sequence? sut/repeating-sequence-re?]]
    (testing (str predicate)
      (is (= 4174379265
             (sut/sum-all-invalid-numbers predicate (sut/get-numeric-sequence sut/test-input)))))))
