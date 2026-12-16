(def steps [[-1 0] [0 1] [1 0] [0 -1]])

(defn parse [text]
  (tabseq [chunk :in (drop 1 (string/split "Room \"" text))
           :let [lines (filter |(not (empty? $)) (map string/trim (string/split "\n" chunk)))
                 n (length (lines 1))]]
    (string/slice (lines 0) 0 1)
    {:template (map |(map string/from-bytes $) (array/slice lines 1 (+ 1 n)))
     :layout (array/slice lines (+ 1 n) (+ 1 n n))}))

(defn bfs [layout start]
  (def n (length layout))
  (def dist @{start 0})
  (def queue @[start])
  (var i 0)
  (while (< i (length queue))
    (def [r c] (queue i))
    (++ i)
    (each [dr dc] steps
      (def p [(+ r dr) (+ c dc)])
      (when (and (= (chr ".") (get-in layout p)) (>= (p 0) 0) (>= (p 1) 0) (nil? (dist p)))
        (put dist p (+ 1 (dist [r c])))
        (array/push queue p))))
  dist)

(defn heap-push [heap item]
  (array/push heap item)
  (var i (- (length heap) 1))
  (while (and (> i 0) (< ((heap i) 0) ((heap (div (- i 1) 2)) 0)))
    (def p (div (- i 1) 2))
    (def tmp (heap i))
    (put heap i (heap p))
    (put heap p tmp)
    (set i p)))

(defn heap-pop [heap]
  (def top (heap 0))
  (def last-item (array/pop heap))
  (unless (empty? heap)
    (put heap 0 last-item)
    (var i 0)
    (var done false)
    (while (not done)
      (def l (+ 1 (* 2 i)))
      (def r (+ 2 (* 2 i)))
      (var m i)
      (when (and (< l (length heap)) (< ((heap l) 0) ((heap m) 0))) (set m l))
      (when (and (< r (length heap)) (< ((heap r) 0) ((heap m) 0))) (set m r))
      (if (= m i)
        (set done true)
        (do (def tmp (heap i))
            (put heap i (heap m))
            (put heap m tmp)
            (set i m)))))
  top)

(defn door-table [n mid neighbours]
  (def ports [[0 mid 0] [mid (- n 1) 1] [(- n 1) mid 2] [mid 0 3]])
  (seq [src :in ports]
    (def dist @{src 0})
    (def heap @[[0 src]])
    (while (not (empty? heap))
      (def [d u] (heap-pop heap))
      (when (= d (dist u))
        (each [v w] (neighbours u)
          (when (< (+ d w) (get dist v math/inf))
            (put dist v (+ d w))
            (heap-push heap [(+ d w) v])))))
    (map dist ports)))

(defn alive? [table d]
  (some |(and (not= $ d) (get-in table [d $])) (range 4)))

(defn crossing [rooms levels]
  (def n (length ((rooms "T") :layout)))
  (def mid (div n 2))
  (var tables
    (tabseq [[name room] :pairs rooms]
      name (let [doors [[0 mid] [mid (- n 1)] [(- n 1) mid] [mid 0]]]
             (seq [a :in doors]
               (def dist (bfs (room :layout) a))
               (map dist doors)))))
  (repeat levels
    (def prev tables)
    (set tables
      (tabseq [[name room] :pairs rooms]
        name (let [t (room :template)]
               (for i 0 n
                 (unless (= i mid)
                   (each [r c d] [[0 i 0] [i (- n 1) 1] [(- n 1) i 2] [i 0 3]]
                     (assert (not (alive? (prev (get-in t [r c])) d))
                             "edge door is live: 4-door shortcut is invalid"))))
               (door-table n mid
                 (fn [[r c d]]
                   (def m (prev (get-in t [r c])))
                   (def [dr dc] (steps d))
                   (def out (seq [e :range [0 4]
                                  :when (and (not= e d) (get-in m [d e]))]
                              [[r c e] (get-in m [d e])]))
                   (when (and (< -1 (+ r dr) n) (< -1 (+ c dc) n))
                     (array/push out [[(+ r dr) (+ c dc) (% (+ d 2) 4)] 1]))
                   out))))))
  (get-in tables ["T" 3 1]))

(defn part1 [rooms]
  (crossing rooms 9))

(defn part2 [rooms]
  nil)

(defn main [& args]
  (def data (parse (slurp (get args 1 "day12/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
