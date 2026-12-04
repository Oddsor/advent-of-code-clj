(ns y2026.d04
  (:require
    [advent-of-code-clj.input :as input]
    [clojure.string :as str]))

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
    (reduce (fn [_ idx]
              (let [characters-at-index (set (remove #{\?} (keep #(get % idx) partitions)))]
                (if (> (count characters-at-index) 1)
                  (reduced false)
                  true)))
            true (range n))))

(defn shortest-pattern [line]
  (first (filter #(test-length line %) (range 1 (inc (count line))))))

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
