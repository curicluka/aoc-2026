(defn parse [text]
  (def graph @{})
  (defn link [a b]
    (put graph a (put (get graph a @{}) b true)))
  (each line (string/split "\n" (string/trim text))
    (def [id rest] (string/split "-" line))
    (def a (scan-number id))
    (each s (string/split "," rest)
      (def b (scan-number s))
      (link a b)
      (link b a)))
  graph)

(defn distances [graph start]
  (def dist @{start 0})
  (var frontier @[start])
  (while (not (empty? frontier))
    (def next @[])
    (each v frontier
      (eachk n (graph v)
        (unless (dist n)
          (put dist n (+ 1 (dist v)))
          (array/push next n))))
    (set frontier next))
  dist)

(defn part1 [graph]
  (def corners (filter |(= 2 (length (graph $))) (keys graph)))
  (def ds (map |(distances graph $) corners))
  (find (fn [v] (apply = (map |($ v) ds))) (keys graph)))

(defn layout [graph]
  (def m (- (math/sqrt (length graph)) 1))
  (def corners (filter |(= 2 (length (graph $))) (keys graph)))
  (def da (distances graph (first corners)))
  (def db (distances graph (find |(= m (da $)) corners)))
  (tabseq [v :keys graph]
    v [(/ (+ (- (da v) (db v)) m) 2)
       (/ (- (+ (da v) (db v)) m) 2)]))

(defn place [graph anchors id]
  (def pos (layout graph))
  (def [[p1 q1] [p2 q2] [p3 q3]] (map |[(pos (first $)) (last $)] anchors))
  (def [u1 u2] (map - p2 p1))
  (def [w1 w2] (map - p3 p1))
  (def [d1 d2] (map - (pos id) p1))
  (def det (- (* u1 w2) (* w1 u2)))
  (def a (/ (- (* w2 d1) (* w1 d2)) det))
  (def b (/ (- (* u1 d2) (* u2 d1)) det))
  (map |(+ $0 (* a (- $1 $0)) (* b (- $2 $0))) q1 q2 q3))

(defn part2 [graph]
  (string/join (map string (place graph [[1 [47 30]] [2 [29 59]] [3 [56 35]]] 2026)) ","))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day06/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
