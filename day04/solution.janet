(defn parse [text]
  (string/split "\n" (string/trim text)))

(defn fits? [code p]
  (def seen @{})
  (var ok true)
  (loop [i :range [0 (length code)] :while ok]
    (def ch (code i))
    (unless (= ch (chr "?"))
      (def k (% i p))
      (if-let [prev (seen k)]
        (when (not= prev ch) (set ok false))
        (put seen k ch))))
  ok)

(defn shortest [code]
  (find |(fits? code $) (range 1 (+ 1 (length code)))))

(defn part1 [codes]
  (sum (map shortest codes)))

(defn part2 [codes]
  (shortest (string ;codes)))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day04/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
