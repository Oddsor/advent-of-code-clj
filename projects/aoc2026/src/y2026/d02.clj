(ns y2026.d02
  (:require
    [advent-of-code-clj.input :as input]
    [clojure.string :as str]
    [medley.core :as medley]))

; # År 2026, Dag 2

; ## Del 1

; `The waypoints appear in a repeating pattern of six colors: red (r), orange (o), yellow (y), green (g), blue (b), and violet (v).`
(def color-cycle [\r \o \y \g \b \v])

(def distances
  (into {} (for [a color-cycle
                 [idx b] (medley/indexed (take 6 (drop 1 (drop-while #(not= a %) (cycle color-cycle)))))]
             {[a b] (inc idx)})))

(distances [\r \v])

(defn move-robot [program]
  (->> (str/trim program)
       (cons \r)            ; starter på rød
       (partitionv 2 1)     ; lag partisjoner som inneholder start->slutt-posisjoner
       (map distances)      ; hver start->slutt-posisjon har en prekalkulert distanse
       (reduce +)))         ; summer avstandene

(= 16 (move-robot "obbvb"))

(delay (move-robot (input/get-input 2026 2)))

; # Del 2

(defn travel-max-distance [program]
  (loop [color->times (frequencies (str/trim program))
         total-distance 0
         current-position \r]
    (if (empty? color->times)
      total-distance
      (let [next-color (apply max-key (fn [color] (distances [current-position color])) (keys color->times))
            extra-roundtrips (- (color->times next-color) 1)
            distance-to-next-color (distances [current-position next-color])
            extra-roundtrip-distance (if (> extra-roundtrips 0)
                                       (* 6 extra-roundtrips)
                                       0)
            distance-for-step (+ distance-to-next-color extra-roundtrip-distance)]
        (recur (dissoc color->times next-color)
               (+ total-distance distance-for-step)
               next-color)))))


(= 33 (travel-max-distance "vrvbvg"))
(= 55 (travel-max-distance "groovyyoyo"))
(= 103 (travel-max-distance "roygbvroygbvroygbv"))

(delay (travel-max-distance (input/get-input 2026 2)))
