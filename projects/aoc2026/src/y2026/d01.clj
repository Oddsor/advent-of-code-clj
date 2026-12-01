^:kindly/hide-code
(ns y2026.d01
  (:require [advent-of-code-clj.input :as input]
            [net.cgrand.xforms :as xf]))

(def test-input "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
")

(defn solve [input]
  (let [container-ids (map parse-long (re-seq #"[0-9]+" input))
        id->occurrences (frequencies container-ids)
        sorted-ids (map key (sort-by val > id->occurrences))]
    {:part-1 (->> sorted-ids
                  (take 3)
                  (reduce *))
     :part-2 (->> sorted-ids
                  (take-last 3)
                  (reduce *))}))

(solve test-input)

(delay (solve (input/get-input 2026 1)))

;; Til slutt, en festlig transducer-variant

(delay
  (transduce (comp (map parse-long)
                   (xf/by-key identity xf/count)
                   (xf/sort-by val >)
                   (map key)
                   (xf/transjuxt {:part-1 (comp (take 3)
                                                (xf/reduce *))
                                  :part-2 (comp (xf/take-last 3)
                                                (xf/reduce *))}))
             (fn ([x] x) ([_ x] x))
             nil
             (String/.split (input/get-input 2026 1) "\n")))
