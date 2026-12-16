(defn parse [text]
  (map |(string/split "\n" $) (string/split "\n\n" (string/trim text))))

(defn find-all [grid ch]
  (seq [[r row] :pairs grid [c x] :pairs row :when (= x (ch 0))] [r c]))

(defn distances [grid start]
  (def dist @{start 0})
  (def queue @[start])
  (var i 0)
  (while (< i (length queue))
    (def [r c] (queue i))
    (++ i)
    (each [dr dc] [[-1 0] [1 0] [0 -1] [0 1]]
      (def p [(+ r dr) (+ c dc)])
      (def ch (get-in grid p))
      (when (and ch (not= ch (chr "#")) (nil? (dist p)))
        (put dist p (+ 1 (dist [r c])))
        (array/push queue p))))
  dist)

(defn cheapest-assignment [costs]
  (def n (length costs))
  (def memo @{})
  (defn best [i used]
    (def key (+ (* i 65536) used))
    (cond
      (= i n) 0
      (memo key) (memo key)
      (let [v (min ;(seq [j :range [0 n]
                          :when (zero? (band used (blshift 1 j)))
                          :let [d (get-in costs [i j])]
                          :when d]
                      (+ d (best (+ i 1) (bor used (blshift 1 j))))))]
        (put memo key v)
        v)))
  (best 0 0))

(defn region-cost [grid]
  (def shelters (find-all grid "S"))
  (def costs (seq [robot :in (find-all grid "@")]
               (def dist (distances grid robot))
               (map dist shelters)))
  (cheapest-assignment costs))

(defn part1 [regions]
  (product (map region-cost regions)))

(defn broadcast-cost [grid]
  (def h (length grid))
  (def w (length (grid 0)))
  (def n (* h w))
  (defn move [p d]
    (def [r c] [(div p w) (% p w)])
    (def [dr dc] ([[-1 0] [1 0] [0 -1] [0 1]] d))
    (def ch (get-in grid [(+ r dr) (+ c dc)]))
    (if (and ch (>= (+ r dr) 0) (>= (+ c dc) 0) (not= ch (chr "#")))
      (+ p (* dr w) dc)
      p))
  (def robots (map (fn [[r c]] (+ (* r w) c)) (find-all grid "@")))
  (def k (length robots))
  (def shelter (map (fn [rb] (def d (distances grid [(div rb w) (% rb w)]))
                      (def [r c] (find |(= (get-in grid $) (chr "S")) (keys d)))
                      (+ (* r w) c))
                    robots))
  (def preds (seq [rb :in robots]
               (def t @{})
               (eachk [r c] (distances grid [(div rb w) (% rb w)])
                 (def p (+ (* r w) c))
                 (for d 0 4
                   (def key (+ (* 4 (move p d)) d))
                   (put t key (array/push (get t key @[]) p))))
               t))
  (defn pair-table [i j]
    (def dist @{(+ (* n (shelter i)) (shelter j)) 0})
    (var front @[[(shelter i) (shelter j)]])
    (var steps 0)
    (while (not (empty? front))
      (++ steps)
      (def next @[])
      (each [a b] front
        (for d 0 4
          (each pa (get (preds i) (+ (* 4 a) d) [])
            (each pb (get (preds j) (+ (* 4 b) d) [])
              (def key (+ (* n pa) pb))
              (unless (dist key)
                (put dist key steps)
                (array/push next [pa pb]))))))
      (set front next))
    dist)
  (def pairs (seq [i :range [0 k] j :range [(+ i 1) k]] [i j (pair-table i j)]))
  (defn estimate [state]
    (if (empty? pairs)
      (get (distances grid [(div (state 0) w) (% (state 0) w)])
           [(div (shelter 0) w) (% (shelter 0) w)])
      (max ;(seq [[i j t] :in pairs] (t (+ (* n (state i)) (state j)))))))
  (def start (tuple ;robots))
  (def goal (tuple ;shelter))
  (def best @{start 0})
  (def buckets @{(estimate start) @[start]})
  (var f (estimate start))
  (var answer nil)
  (while (nil? answer)
    (each s (get buckets f [])
      (def g (best s))
      (when (and (nil? answer) (= f (+ g (estimate s))))
        (if (= s goal)
          (set answer g)
          (for d 0 4
            (def nxt (tuple ;(map |(move $ d) s)))
            (when (< (+ g 1) (get best nxt math/inf))
              (put best nxt (+ g 1))
              (def nf (+ g 1 (estimate nxt)))
              (put buckets nf (array/push (get buckets nf @[]) nxt)))))))
    (++ f))
  answer)

(defn part2 [regions]
  (product (map broadcast-cost regions)))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day10/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
