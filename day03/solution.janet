(defn parse [text]
  (string/split "\n" (string/trim text)))

(defn tree? [grid r c]
  (and (>= r 0) (>= c 0)
       (= (chr "#") (get-in grid [r c]))))

(defn part1 [grid]
  (var count 0)
  (eachk r grid
    (eachk c (grid r)
      (when (tree? grid r c)
        (for d 1 (length grid)
          (when (and (tree? grid r (+ c d))
                     (tree? grid (+ r d) c)
                     (tree? grid (+ r d) (+ c d)))
            (++ count))))))
  count)

(defn part2 [grid]
  (def trees (seq [[r row] :pairs grid
                   [c ch] :pairs row
                   :when (= ch (chr "#"))]
               [r c]))
  (var count 0)
  (each [r1 c1] trees
    (each [r2 c2] trees
      (def dr (- r2 r1))
      (def dc (- c2 c1))
      (when (and (>= dc 1) (>= dr 0)
                 (tree? grid (+ r1 dc) (- c1 dr))
                 (tree? grid (+ r2 dc) (- c2 dr)))
        (++ count))))
  count)

(defn main [& args]
  (def data (parse (slurp (get args 1 "day03/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
