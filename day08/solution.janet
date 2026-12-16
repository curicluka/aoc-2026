(defn parse [text]
  (def [seed start len] (map |(string/trim (last (string/split ":" $)))
                             (string/split "\n" (string/trim text))))
  {:seed seed :start (scan-number start) :len (scan-number len)})

(defn letter-at [seed i]
  (def l (length seed))
  (if (<= i l)
    (seed (- i 1))
    (do
      (var n (math/floor (math/sqrt (* 2 (- i l)))))
      (while (> (+ l (/ (* n (+ n 1)) 2)) (- i 1)) (-- n))
      (while (< (+ l (/ (* (+ n 1) (+ n 2)) 2)) i) (++ n))
      (def step (+ n 1))
      (def j (- i l (/ (* n (+ n 1)) 2) 1))
      (letter-at seed (+ step (- step 1 j))))))

(defn password [{:seed seed :start start :len len}]
  (string/from-bytes ;(map |(letter-at seed $) (range start (+ start len)))))

(defn part1 [input]
  (password input))

(defn part2 [input]
  (password (merge input {:start (+ (input :start) 100000000000000)})))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day08/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
