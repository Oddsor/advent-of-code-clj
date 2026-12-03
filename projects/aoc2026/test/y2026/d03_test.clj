(ns y2026.d03-test
  (:require [clojure.test :refer [deftest is testing are]]
            [y2026.d03 :as sut]))

(def test-1 "#.###
.##.#
##.##
.#.#.
.##.#
")

(def test-5 "#.#.#
.....
#.#.#
.....
#.#.#")

(def test-2 "#...#..
.......
..#...#
.......
#...#..
.......
..#...#")

(def test-30 "#####
#####
#####
#####
#####
")

(deftest part-1-test
  (are [test-input expected-result] (= (sut/part-1 test-input) expected-result)
    test-1 1
    test-5 5
    test-2 2
    test-30 30))

(deftest remaining-trees-test
  (testing "Algorithm for finding out where the two remaining trees need to be in order to be in a square formation, given two of the trees."
    (are [first-tree other-tree result] (= (sut/remaining-tree-locations first-tree other-tree) result)
      [0 4] [4 6] [[2 0] [6 2]]

      [0 0] [0 4] [[4 0] [4 4]]

      [2 2] [2 4] [[4 2] [4 4]])))

(def test-2-5 "#.###
.##.#
##.##
.#.#.
.##.#")

(def test-2-196 "#######
#######
#######
#######
#######
#######
#######
")

(deftest part-2-test
  (is (= 5 (sut/solve test-2-5)))
  (is (= 196 (sut/solve test-2-196))))

(deftest solve-part-1-test
  (testing "By providing the lock-rotation? option, can we use the algorithm developed for part 2 to solve part 1?"
    (is (= 1 (sut/solve test-2-5 :lock-rotation? true))) 
    (is (= 91 (sut/solve test-2-196 :lock-rotation? true)))
    (is (= 30 (sut/solve test-30 :lock-rotation? true)))))
