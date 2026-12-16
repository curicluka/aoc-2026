(def grammar
  (peg/compile
    ~{:name (<- :w+)
      :num (number (* (? (set "+-")) :d+))
      :pair (group (* :num "," :num))
      :main (+ (* :name " is at " (constant :at) :pair)
               (* :name " is " (constant :from) :pair " from " :name)
               (* :name " is between " (constant :between) :name " and " :name))}))

(defn parse [text]
  (map |(peg/match grammar $) (string/split "\n" (string/trim text))))

(defn rules-by-name [lines]
  (tabseq [[name & rule] :in lines] name rule))

(defn locate [rules name &opt memo]
  (default memo @{})
  (or (memo name)
      (let [[kind a b] (rules name)
            pos (case kind
                  :at a
                  :from (map + a (locate rules b memo))
                  :between (map |(/ (+ $0 $1) 2)
                                (locate rules a memo)
                                (locate rules b memo)))]
        (put memo name pos)
        pos)))

(defn fmt [pos]
  (string/join (map string pos) ","))

(defn equation [[n kind a b]]
  (def coefs @{})
  (defn add [k c] (put coefs k (+ c (get coefs k 0))))
  (case kind
    :at (do (add n 1) [coefs a])
    :from (do (add n 1) (add b -1) [coefs a])
    :between (do (add n 2) (add a -1) (add b -1) [coefs [0 0]])))

(defn subtract [[coefs const] k [pcoefs pconst]]
  (def f (coefs k))
  (def out (table ;(kvs coefs)))
  (eachp [v c] pcoefs
    (def new (- (get out v 0) (* f c)))
    (if (zero? new) (put out v nil) (put out v new)))
  [out (map |(- $0 (* f $1)) const pconst)])

(defn solve [lines]
  (def pivots @{})
  (each line lines
    (var eq (equation line))
    (while (def k (find |(pivots $) (keys (eq 0))))
      (set eq (subtract eq k (pivots k))))
    (unless (empty? (eq 0))
      (def k (first (keys (eq 0))))
      (def f ((eq 0) k))
      (def norm [(tabseq [[v c] :pairs (eq 0)] v (/ c f))
                 (map |(/ $ f) (eq 1))])
      (eachp [pk prow] pivots
        (when ((prow 0) k)
          (put pivots pk (subtract prow k norm))))
      (put pivots k norm)))
  pivots)

(defn part1 [lines]
  (fmt (locate (rules-by-name lines) "SHOVEL")))

(defn part2 [lines]
  (def [coefs pos] ((solve lines) "X"))
  (assert (= 1 (length coefs)) "X is not uniquely determined")
  (fmt (map math/round pos)))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day07/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
