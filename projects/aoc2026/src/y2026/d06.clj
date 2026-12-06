(ns y2026.d06
  (:require
    [advent-of-code-clj.input :as input]
    [advent-of-code-clj.utils :as utils]
    [clojure.core.reducers :as r]))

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

(def test-graph (parse-input test-input))

(defn part-1 [input]
  (let [graph (parse-input input)]
    (->> (for [node (keys graph)]
           [node (count (seq (utils/breadth-search graph node)))])
         (apply min-key second))))

(part-1 test-input)

(delay (part-1 (input/get-input 2026 6)))

; ## Del 2

(parse-input test-input)

(def real-graph (parse-input (input/get-input 2026 6)))

(real-graph 3)

(def initial-positions-test {1 [11 20]
                             2 [10 22]
                             3 [12 20]})

(def initial-positions-real {1 [47 30]
                             2 [29 59]
                             3 [56 35]})

(defn steps-to-coordinate [[ax ay] [bx by]]
  (+ (abs (- ax bx))
     (abs (- ay by))))

(steps-to-coordinate [12 20] [11 20])

(defn steps-to-node [graph start-node target-node]
  (count (take-while #(and (not-empty %)
                           (not-any? #{target-node} %))
                     (utils/breadth-search graph start-node))))

(steps-to-node test-graph 1 6)

(defn fits-at-coordinate? [graph initial-positions node coordinate]
  (->> initial-positions
       (every? (fn [[k v]]
                 (= (steps-to-node graph node k) (steps-to-coordinate v coordinate))))))

(fits-at-coordinate? test-graph initial-positions-test 6 [11 21])

(defn adjacent-coordinates [known-positions]
  (let [known-position-set (set (vals known-positions))]
    (into [] (comp
               (mapcat #(apply utils/adjacent-hv %))
               (remove known-position-set)) known-position-set)))

(adjacent-coordinates initial-positions-test)

(defn find-guaranteed-position [graph known-positions]
  (let [possible-positions (adjacent-coordinates known-positions)
        nodes-to-consider (sequence (comp (remove known-positions)
                                          (filter (fn [node] (some known-positions (graph node)))))
                                    (keys graph))]
    (r/fold 100 merge (fn [valid-positions position]
                        (let [valid-node (reduce (fn [valid-node node]
                                                   (if (fits-at-coordinate? graph known-positions node position)
                                                     (if valid-node (reduced nil) node)
                                                     valid-node)) nil nodes-to-consider)]
                          (if valid-node
                            (assoc valid-positions valid-node position)
                            valid-positions))) possible-positions)))

(find-guaranteed-position test-graph initial-positions-test)

(defn brute-force-search [graph stop-node known-positions]
  (let [guaranteed-positions (find-guaranteed-position graph known-positions)]
    (if (or (empty? guaranteed-positions)
            (guaranteed-positions stop-node))
      (guaranteed-positions stop-node)
      (recur graph stop-node (merge known-positions guaranteed-positions)))))

(brute-force-search test-graph 7 initial-positions-test)

(comment
  ; For treg, tar 4 minutter
  (time (brute-force-search real-graph 2026 initial-positions-real)))
