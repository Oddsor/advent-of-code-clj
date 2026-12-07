(ns y2026.d07
  (:require
    [medley.core :as medley]
    [advent-of-code-clj.input :as input]))

(def test-input "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
")

(defn get-position [line]
  (when-let [[_ location x y] (doto (re-matches #"([A-Z]+) is at (.*),(.*)" line) println)]
    {(keyword location) {:type :exact
                         :x (Integer/parseInt x)
                         :y (Integer/parseInt y)}}))

(defn get-between-position [line]
  (when-let [match (re-matches #"(\w+) is between (\w+) and (\w+)" line)]
    (let [[pos p1 p2] (mapv keyword (drop 1 match))]
      {pos {:type :between
            :p1 p1
            :p2 p2}})))

(defn get-relative-position [line]
  (when-let [[_ pos rel-x rel-y from] (re-matches #"(\w+) is (\+?-?\d+),(\+?-?\d+) from (\w+)" line)]
    {(keyword pos) {:type :rel
                    :x (Integer/parseInt rel-x)
                    :y (Integer/parseInt rel-y)
                    :from (keyword from)}}))

(defn parse-input [input]
  (let [input-lines (-> input
                        String/.trim
                        (String/.split "\n")
                        vec)]
    (into {} (map (some-fn get-position get-relative-position get-between-position)) input-lines)))

(parse-input test-input)

(defn calculate-position [ruleset field]
  )

(calculate-position (parse-input test-input) :SHOVEL)
