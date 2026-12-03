(ns y2026.d03
  (:require
    [advent-of-code-clj.input :as input]
    [advent-of-code-clj.matrix :as mx]
    [taoensso.tufte :as t]))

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
  (t/p :num-squares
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
                      (range (inc x) max-x))))))

(defn part-1 [input]
  (t/p :part-1
       (let [matrix (t/p :mx (mx/text->matrix input))]
         (reduce-kv (fn [acc y row]
                      (t/p :inner-loop
                           (let [max-x (- (count row) 1)]
                             (+ acc (reduce (fn [acc x]
                                              (+ acc (num-squares matrix y x)))
                                            0 (range max-x))))))
                    0 (t/p :subvec (subvec matrix 0 (- (count matrix) 1)))))))

(= 1 (part-1 test-1))
(= 5 (part-1 test-5))
(= 2 (part-1 test-2))
(= 30 (part-1 test-30))

(delay (part-1 (input/get-input 2026 3)))

(comment
  (t/add-handler! :console (t/handler:console))
  (t/profile {:level :info}
             (part-1 (t/p :input (input/get-input 2026 3)))))

