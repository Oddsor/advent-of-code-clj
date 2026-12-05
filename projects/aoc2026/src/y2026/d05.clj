(ns y2026.d05
  (:require
    [advent-of-code-clj.input :as input] 
    [advent-of-code-clj.utils :as utils]))

; # 2026, dag 5

; ## Del 1

(def test-input "[9] [*9] [/2] [1->9] [oct] [bksp]")

(defn parse-input [input]
  (let [input (-> input 
                  (String/.replaceAll "[\n\\[\\]]" "") 
                  (String/.split " "))]
    (vec input)))

(parse-input test-input)

(defn replace-nums [n from to]
  (Integer/parseInt (String/.replaceAll (str n) (str from) (str to))))

(defn to-oct [n]
  (Integer/parseInt (Integer/toString n 8)))

(defn append-number [acc x]
  (+ (* acc 10) x))

(defn button->function [button]
  (cond (= "bksp" button) #(quot % 10)
        (= "oct" button) #(to-oct %)
        (String/.startsWith button "*") #(* % (Integer/parseInt (subs button 1)))
        (String/.startsWith button "/") #(Math/floorDiv % (Integer/parseInt (subs button 1)))
        (String/.contains button "->") (let [[from to] (String/.split button "->")]
                                         #(replace-nums % (Integer/parseInt from) (Integer/parseInt to)))
        :else #(append-number % (Integer/parseInt button))))

(defn solve [all? input]
  (let [input (parse-input input)
        button-functions (map button->function input)
        take-fn (if all?
                  (take-while seq)
                  (take 4))
        press-all-buttons (fn [number]
                            (->> button-functions
                                 (map #(% number))
                                 (remove #(>= % 10000))))]
    (->> (utils/breadth-search press-all-buttons 0)
         (transduce (comp
                      take-fn
                      (mapcat identity)
                      (distinct)) +))))

(= 4268 (solve false test-input))

(delay (solve false (input/get-input 2026 5)))

; ## Del 2

(= 35332647 (solve true test-input))

(delay (solve true (input/get-input 2026 5)))
