(defn parse [text]
  (map scan-number (string/split "\n" (string/trim text))))

(defn by-count [ids cmp]
  (def counts (frequencies ids))
  (sorted (keys counts) |(cmp (counts $0) (counts $1))))

(defn part1 [ids]
  (product (take 3 (by-count ids >))))

(defn part2 [ids]
  (product (take 3 (by-count ids <))))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day01/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
