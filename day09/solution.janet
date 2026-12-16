(def dirs [[-1 0] [0 1] [1 0] [0 -1]])

(def shapes
  {(chr "|") [true false true false]
   (chr "-") [false true false true]
   (chr "F") [false true true false]
   (chr "7") [false false true true]
   (chr "L") [true true false false]
   (chr "J") [true false false true]})

(def cost
  {(chr "|") 2 (chr "-") 3 (chr "F") 5 (chr "7") 7 (chr "L") 11 (chr "J") 13})

(defn parse [text]
  (string/split "\n" (string/trim text)))

(defn candidates [grid]
  (seq [row :in grid]
    (seq [ch :in row]
      (cond
        (= ch (chr "#")) nil
        (= ch (chr ".")) (keys shapes)
        [ch]))))

(defn deduce [grid]
  (def cands (candidates grid))
  (defn at [r c] (get-in cands [r c]))
  (defn supported? [shape r c]
    (all (fn [d]
           (def [dr dc] (dirs d))
           (def need ((shapes shape) d))
           (def other (at (+ r dr) (+ c dc)))
           (if (and other (>= (+ r dr) 0) (>= (+ c dc) 0))
             (some |(= need ((shapes $) (% (+ d 2) 4))) other)
             (not need)))
         (range 4)))
  (var changed true)
  (while changed
    (set changed false)
    (eachk r cands
      (eachk c (cands r)
        (when-let [cs (at r c)]
          (def kept (filter |(supported? $ r c) cs))
          (when (< (length kept) (length cs))
            (put-in cands [r c] kept)
            (set changed true))))))
  cands)

(defn print-time [grid]
  (def cands (deduce grid))
  (sum (seq [r :range [0 (length cands)]
             c :range [0 (length (cands r))]
             :let [cs (get-in cands [r c])]
             :when (and cs (= 1 (length cs)))]
         (* (cost (cs 0)) (+ 1 r (* 1000 c))))))

(defn part1 [grid]
  (print-time grid))

(defn board [grid]
  (def h (length grid))
  (def w (length (grid 0)))
  (defn open? [r c]
    (and (>= r 0) (< r h) (>= c 0) (< c w)
         (not= (chr "#") (get-in grid [r c]))))
  (def edges @[])
  (def links @{})
  (defn link [id e d] (put links id (array/push (get links id @[]) [e d])))
  (for r 0 h
    (for c 0 w
      (when (open? r c)
        (def a (+ (* r w) c))
        (unless (links a) (put links a @[]))
        (each d [1 2]
          (def [dr dc] (dirs d))
          (when (open? (+ r dr) (+ c dc))
            (def b (+ (* (+ r dr) w) c dc))
            (def e (length edges))
            (array/push edges [a b])
            (link a e d)
            (link b e (% (+ d 2) 4)))))))
  {:w w :edges edges :links links})

(defn root [parent x]
  (var x x)
  (while (not= x (parent x))
    (put parent x (parent (parent x)))
    (set x (parent x)))
  x)

(defn propagate [{:edges edges :links links} state]
  (def cells (length links))
  (var ok true)
  (var changed true)
  (while (and ok changed)
    (set changed false)
    (eachp [_ ls] links
      (def on (count |(= true (state ($ 0))) ls))
      (def unknown (filter |(nil? (state ($ 0))) ls))
      (cond
        (or (> on 2) (< (+ on (length unknown)) 2)) (set ok false)
        (empty? unknown) nil
        (= on 2) (do (each [e] unknown (put state e false)) (set changed true))
        (= (+ on (length unknown)) 2) (do (each [e] unknown (put state e true)) (set changed true))))
    (when ok
      (def parent (tabseq [id :keys links] id id))
      (def size (tabseq [id :keys links] id 1))
      (def ends (tabseq [id :keys links] id 0))
      (var on-total 0)
      (eachp [e [a b]] edges
        (when (= true (state e))
          (++ on-total)
          (def ra (root parent a))
          (def rb (root parent b))
          (if (= ra rb)
            (when (< (size ra) cells) (set ok false))
            (do (put parent ra rb)
                (put size rb (+ (size ra) (size rb)))))))
      (when (and ok (< on-total (- cells 1)))
        (eachp [e [a b]] edges
          (when (and (nil? (state e)) (= (root parent a) (root parent b)))
            (put state e false)
            (set changed true))))))
  ok)

(defn search [b state]
  (when (propagate b state)
    (if-let [e (find |(nil? (state $)) (range (length (b :edges))))]
      (or (search b (put (array/slice state) e true))
          (search b (put (array/slice state) e false)))
      state)))

(defn shape-of [ls state]
  (def on (sort (seq [[e d] :in ls :when (state e)] d)))
  (find |(deep= on (seq [d :range [0 4] :when ((shapes $) d)] d)) (keys shapes)))

(defn part2 [grid]
  (def b (board grid))
  (def w (b :w))
  (def state (array/new-filled (length (b :edges)) nil))
  (eachp [id ls] (b :links)
    (def ch (get-in grid [(div id w) (% id w)]))
    (when-let [conn (shapes ch)]
      (each [e d] ls (put state e (conn d)))))
  (def solved (search b state))
  (sum (seq [[id ls] :pairs (b :links)]
         (* (cost (shape-of ls solved))
            (+ 1 (div id w) (* 1000 (% id w)))))))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day09/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
