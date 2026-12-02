(def colors (string/bytes "roygbv"))

(defn parse [text]
  (map |(index-of $ colors) (string/trim text)))

(defn step [from to]
  (def d (mod (- to from) 6))
  (if (zero? d) 6 d))

(defn part1 [program]
  (var pos 0)
  (var total 0)
  (each c program
    (+= total (step pos c))
    (set pos c))
  total)

(defn part2 [program]
  (def left (frequencies program))
  (var pos 0)
  (var total 0)
  (repeat (length program)
    (def c (find |(pos? (get left $ 0))
                 (map |(mod (- pos $) 6) (range 6))))
    (-- (left c))
    (+= total (step pos c))
    (set pos c))
  total)

(defn main [& args]
  (def data (parse (slurp (get args 1 "day02/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
