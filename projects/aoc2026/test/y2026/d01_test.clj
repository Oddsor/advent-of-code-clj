(ns y2026.d01-test
  (:require [clojure.test :refer [deftest is]]
            [y2026.d01 :as sut]))

(def result (sut/solve sut/test-input))

(deftest part-1
  (is (= 186276 (:part-1 result))))

(deftest part-2
  (is (= 193050 (:part-2 result))))
