(ns microwave
  (:require
    [clojure.string :as str]))


(def input
  "[0->9] [bksp] [1->9] [/2] [oct] [3] [2] [*9] [*5]")


(defn- handle-op
  [curr op]
  (case (first op)
    \* (* curr (parse-long (subs op 1)))
    \/ (int (/ curr (parse-long (subs op 1))))
    \o (parse-long (Integer/toOctalString curr))
    \b (int (/ curr 10))
    (if (str/includes? op "->")
      (let [[x y] (str/split op #"->")]
        (parse-long (str/replace (str curr) x y)))
      (parse-long (str curr op)))))


(defn parse-ops
  [input]
  (map second (re-seq #"\[([^]]+)\]" input)))


(defn- combos
  [ops]
  (for [x ops, y ops, z ops]
    [x y z]))


(def ops (parse-ops input))


(comment

  
  ;; part 1
  (->> 
    input
    (parse-ops)
    (combos)
    (map (fn run-ops
           [opseq]
           (reduce handle-op 0 opseq)))
    (distinct)
    (reduce +))

  ;; part 2
  (let [handle-op* (fn handle-op*
                     [curr op]
                     (let [x (handle-op curr op)]
                       (if (<= 10000 x)
                         curr
                         x)))]
    (loop [seen #{}, opseqs (map vector ops)]
      (if-let [opseq (first opseqs)]
        (let [n (reduce handle-op* 0 opseq)]
          (if (seen n)
            (recur seen (rest opseqs))
            (recur
              (conj seen n)
              (into opseqs (map (partial conj opseq) ops)))))
        (reduce + seen))))
  
  )
