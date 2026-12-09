(ns y2026.d09 
  (:require
    [advent-of-code-clj.input :as input]
    [advent-of-code-clj.matrix :as mx]
    [clojure.core.match :as m]
    [advent-of-code-clj.utils :as utils]))

(def test-board (mx/text->matrix "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
"))

(def edge-vector {:north [-1 0]
                  :south [1 0]
                  :west [0 -1]
                  :east [0 1]})
(defn neighbours [[y x]]
  {:north [(+ y -1) x]
   :south [(+ y 1) x]
   :west [y (+ x -1)]
   :east [y (+ x 1)]})

(mx/coord-map-fixed test-board)
(defn populate-corners [mx-map node]
  (let [n (update-vals (neighbours node) mx-map)]
    (m/match n
      [{:north (:or nil \#)}] \F)))

(comment
  (populate-corners (mx/coord-map-fixed test-board) [0 0])
  )
