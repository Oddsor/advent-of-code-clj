(ns y2026.d04
  (:require
    [advent-of-code-clj.input :as input]
    [clojure.string :as str]
    [medley.core :as medley]
    [net.cgrand.xforms :as xf]))

; # 2026, dag 4

; ## Del 1

(def test-input "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???")

(defn test-length [line n]
  (let [partitions (partitionv-all n line)]
    (->> (range n)
         (not-any? (fn [idx]
                     (> (xf/count (comp (keep #(get % idx nil))
                                        (remove #{\?})
                                        (distinct))
                                  partitions) 
                        1))))))

(defn shortest-pattern [line]
  (->> (range 1 (inc (count line)))
       (medley/find-first #(test-length line %))))

(defn solve [input]
  (let [lines (str/split-lines input)]
    (transduce (map shortest-pattern) + lines)))

(solve test-input)

(delay (solve (input/get-input 2026 4)))

; ## Del 2

; Kan bruke samme algoritme fra del 1 for å løse denne oppgaven

(def test-input-p2 "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r")

(def test-long-string (str/replace test-input-p2 "\n" ""))

(solve test-long-string)

(delay
  (solve (str/replace (input/get-input 2026 4) "\n" "")))
