(ns y2026.d06 
  (:require
    [advent-of-code-clj.input :as input]
    [advent-of-code-clj.utils :as utils]
    [medley.core :as medley]))

; # 2026, dag 6

; ## Del 1

(def test-input "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")

(defn parse-input [input]
  (->> (String/.split input "\n")
       (mapcat #(let [[from & to] (map Integer/parseInt (String/.split % "[-,]"))]
                  (mapcat (fn [t] [{from [t]} {t [from]}]) to)))
       (apply merge-with into)))


(defn part-1 [input]
  (let [graph (parse-input input)]
    (->> (for [node (keys graph)]
           [node (count (seq (utils/breadth-search graph node)))])
         (apply min-key second))))

(part-1 test-input)

(part-1 (input/get-input 2026 6))

; ## Del 2

(parse-input test-input)

(def real-input (parse-input (input/get-input 2026 6)))

(real-input 3)

(def initial-positions-test {1 [11 20]
                             2 [10 22]
                             3 [12 20]})

(def initial-positions-real {1 [47 30]
                             2 [29 59]
                             3 [56 35]})

(defn light-at-coordinate [remaining-lights positioned-lights [x y]]
  remaining-lights)

(light-at-coordinate (medley/remove-keys #{1 2 3} (parse-input test-input)) initial-positions-test [12 20] )
