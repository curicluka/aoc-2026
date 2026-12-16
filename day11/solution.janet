(def grammar
  (peg/compile
    ~{:num (number (* (? "-") :d+))
      :op (+ (* "acc + " (constant :add) :num)
             (* (constant :sub) :num " - acc"))
      :cond (+ (* " if acc " (<- (set "<>")) " " :num)
               (* (constant nil) (constant nil)))
      :main (* "acc = " :op :cond -1)}))

(defn parse [text]
  (map |(peg/match grammar $) (string/split "\n" (string/trim text))))

(defn step [acc [op x test y]]
  (if (case test
        "<" (< acc y)
        ">" (> acc y)
        true)
    (if (= op :add) (+ acc x) (- x acc))
    acc))

(defn run [program acc]
  (reduce step acc program))

(defn part1 [program]
  (run program 2026))

(defn clip [ranges lo hi]
  (seq [[a b] :in ranges
        :let [a (max a lo) b (min b hi)]
        :when (<= a b)]
    [a b]))

(defn merge-ranges [ranges]
  (def out @[])
  (each [a b] (sorted ranges)
    (def prev (last out))
    (if (and prev (<= a (+ 1 (prev 1))))
      (put out (- (length out) 1) [(prev 0) (max b (prev 1))])
      (array/push out [a b])))
  out)

(defn undo [ranges [op x test y]]
  (def before (if (= op :add)
                (map (fn [[a b]] [(- a x) (- b x)]) ranges)
                (map (fn [[a b]] [(- x b) (- x a)]) ranges)))
  (def [yes no] (case test
                  "<" [[math/-inf (- y 1)] [y math/inf]]
                  ">" [[(+ y 1) math/inf] [math/-inf y]]
                  [[math/-inf math/inf] [1 0]]))
  (merge-ranges [;(clip before ;yes) ;(clip ranges ;no)]))

(defn sources [program target]
  (reduce undo @[[target target]] (reverse program)))

(defn part2 [program]
  (sum (map (fn [[a b]] (+ 1 (- b a))) (sources program 2026))))

(defn main [& args]
  (def data (parse (slurp (get args 1 "day11/input.txt"))))
  (print "Part 1: " (part1 data))
  (print "Part 2: " (part2 data)))
