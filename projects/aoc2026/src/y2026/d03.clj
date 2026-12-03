(ns y2026.d03
  (:require
    [advent-of-code-clj.input :as input]
    [advent-of-code-clj.matrix :as mx]
    [medley.core :as medley]))

; # 2026, dag 3

; ## Del 1

(defn num-squares [matrix y x]
  (let [current-row (matrix y)
        increment-if-square (fn [acc idx]
                              (let [width (- idx x)
                                    other-row (get matrix (+ y width) nil)]
                                (if (= \# (get other-row idx nil) (get other-row x nil))
                                  (inc acc)
                                  acc)))]
    (if (not= \# ((matrix y) x))
      0
      (transduce (filter #(= \# (current-row %)))
                 (completing increment-if-square)
                 0
                 (range (inc x) (count current-row))))))

(defn part-1 [input]
  (let [matrix (mx/text->matrix input)]
    (reduce-kv (fn [acc y row]
                 (let [max-x (- (count row) 1)]
                   (+ acc (reduce (fn [acc x]
                                    (+ acc (num-squares matrix y x)))
                                  0 (range max-x)))))
               0 (subvec matrix 0 (- (count matrix) 1)))))

(delay (part-1 (input/get-input 2026 3)))

; ## Del 2

(defn tree-coordinates [matrix]
  (->> matrix
       mx/coord-map-fixed
       (medley/filter-vals #{\#})
       keys
       set))

(defn remaining-tree-locations [[ay ax] [by bx]]
  (let [dx (- bx ax)
        dy (- by ay)]
    [[(+ ay dx) (- ax dy)]
     [(+ by dx) (- bx dy)]]))

(defn find-valid-set-of-trees [tree-set tree other-tree]
  (let [[c d] (remaining-tree-locations tree other-tree)]
    (when (and (tree-set c) (tree-set d))
      #{tree other-tree c d})))

(defn solve [input & {:keys [lock-rotation?] :or {lock-rotation? false}}]
  (let [matrix (mx/text->matrix input)
        trees (tree-coordinates matrix)]
    (->> trees
         (reduce (fn [acc tree]
                   (let [tree-y (first tree)]
                     (transduce (comp (remove #{tree})
                                      (if lock-rotation?
                                        (filter (fn [[other-y _]] (= tree-y other-y)))
                                        identity)
                                      (keep #(find-valid-set-of-trees trees tree %)))
                                conj!
                                acc
                                trees)))
                 (transient #{}))
         count)))

(delay (solve (input/get-input 2026 3)))

; Kan låse rotasjon for å løse del 1 med del 2-algoritmen:
(delay (solve (input/get-input 2026 3) :lock-rotation? true))
