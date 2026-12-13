(ns y2026.d11 
  (:require
    [advent-of-code-clj.input :as input]))

; # 2026, dag 11

; ## Del 1

(def test-input "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359")

(defn parse-arg [arg]
  (if (= "acc" arg)
    'acc
    (parse-long arg)))

(defn line->op [line]
  (let [xs (String/.split (String/.replace line "acc = " "") " ")
        [arg1 operator arg2] (take-while (complement #{"if"}) xs)
        operation (list (read-string operator)
                        (parse-arg arg1)
                        (parse-arg arg2))
        [iff ifarg1 pred ifarg2] (drop-while (complement #{"if"}) xs)]
    ['acc
     (if iff
       (list 'if (list (read-string pred)
                       (parse-arg ifarg1)
                       (parse-arg ifarg2))
             operation
             'acc)
       operation)]))

(defn input->function-form [input]
  (let [lines (String/.split (String/.trim input) "\n")]
    (list 'fn ['acc]
          (list 'let (vec (mapcat line->op lines))
                'acc))))

(input->function-form test-input)

(defn part-1 [input]
  (let [fun (eval (input->function-form input))]
    (fun 2026)))

(part-1 test-input)

(part-1 (input/get-input 2026 11))
