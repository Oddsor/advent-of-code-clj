(ns y2026.d03
  (:require
    [advent-of-code-clj.input :as input]
    [advent-of-code-clj.matrix :as mx]))

; # 2026, dag 3

; ## Del 1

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

(mx/text->matrix test-5)

(defn num-squares [matrix y x]
  (let [max-y (count matrix)
        current-row (matrix y)
        max-x (count current-row)
        increment-if-square (fn [acc idx]
                              (let [width (- idx x)
                                    by (+ y width)]
                                (if (and (not (>= by max-y))
                                         (= \# ((matrix by) idx) ((matrix by) x)))
                                  (inc acc)
                                  acc)))]
    (if (not= \# ((matrix y) x))
      0
      (transduce (filter #(= \# (current-row %)))
                 (completing increment-if-square)
                 0
                 (range (inc x) max-x)))))

(defn part-1 [input]
  (let [matrix (mx/text->matrix input)]
    (reduce-kv (fn [acc y row]
                 (let [max-x (- (count row) 1)]
                   (+ acc (reduce (fn [acc x]
                                    (+ acc (num-squares matrix y x)))
                                  0 (range max-x)))))
               0 (subvec matrix 0 (- (count matrix) 1)))))

(= 1 (part-1 test-1))
(= 5 (part-1 test-5))
(= 2 (part-1 test-2))
(= 30 (part-1 test-30))

(delay (part-1 (input/get-input 2026 3)))

; ## Del 2

