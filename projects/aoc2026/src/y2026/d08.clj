(ns y2026.d08 
  (:require
    [advent-of-code-clj.input :as input]))

; # 2026, dag 8

; ## Del 1

(def test-input "Seed: abcde
Password start: 60
Password length: 8
")

(defn parse-input [input]
  (let [[start-string offset-str len-str] (String/.split input "\n")
        [_ offset _] (re-matches #".*?(\d+)" offset-str)
        [_ len _] (re-matches #".*?(\d+)" len-str)
        offset-value (Integer/parseInt offset)
        len-value (Integer/parseInt len)
        desired-length (+ (dec offset-value) len-value)]
    {:start-string (subs start-string (count "Seed: "))
     :offset (dec offset-value)
     :len len-value
     :target-length desired-length}))

(parse-input test-input)

(defn part-1 [input]
  (let [{:keys [start-string target-length offset]} (parse-input input)]
    (loop [curr-str start-string
           idx 0]
      (let [n-string (apply str (subs curr-str 1) 
                            (reverse (subs curr-str 0 (inc idx))))] 
        (if (>= (+ idx (count n-string)) target-length)
          (subs n-string (- offset (inc idx)) (- target-length (inc idx)))
          (recur n-string (inc idx)))))))

(= "dceacbed" (part-1 test-input))

(= "sjgdckfjgdpsdcsj"
   (part-1 (input/get-input 2026 8)))

; ## Del 2

(comment
  (defn part-2 [input]
    (let [{:keys [start-string target-length offset]} (parse-input input)]
      (loop [curr-str start-string
             idx 0]
        (let [n-string (apply str curr-str (reverse (subs curr-str idx (+ idx (inc idx)))))]
          (if (>= (count n-string) (+ target-length 100000000000000))
            (subs n-string (+ offset 100000000000000) target-length)
            (recur n-string (inc idx)))))))
  

  #_(part-2 test-input)
  )
