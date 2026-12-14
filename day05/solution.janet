(defn num [s] (scan-number s))

(defn button [name]
  (cond
    (= name "oct") |(num (string/format "%o" $))
    (= name "bksp") |(div $ 10)
    (string/has-prefix? "*" name) (let [a (num (string/slice name 1))] |(* $ a))
    (string/has-prefix? "/" name) (let [a (num (string/slice name 1))] |(div $ a))
    (string/find "->" name)
    (let [[a b] (string/split "->" name)]
      |(num (string/replace-all a b (string $))))
    |(if (zero? $) (num name) (num (string $ name)))))

(defn parse [text]
  (map |(button (string/slice $ 1 -2))
       (string/split " " (string/trim text))))


(defn reachable [buttons presses &opt limit]
  (default limit math/inf)
  (def press |(let [n ($1 $0)] (if (> n limit) $0 n)))
  (def seen @{0 true})
  (var frontier @[0])
  (var left presses)
  (while (and (> left 0) (not (empty? frontier)))
    (set frontier (distinct (seq [v :in frontier b :in buttons
                                  :let [n (press v b)] :unless (seen n)]
                              n)))
    (each v frontier (put seen v true))
    (-- left))
  (keys seen))

(defn part1 [buttons]
  (sum (reachable buttons 3)))

(defn part2 [buttons]
  (sum (reachable buttons math/inf 9999)))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day05/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))


