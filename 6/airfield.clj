(ns airfield
  (:require
    [clojure.string :as str])
  (:import
    clojure.lang.PersistentVector
    java.util.PriorityQueue))


(def instructions
  "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")


(defn parse
  [instructions]
  (reduce
    (fn [g line]
      (let [[x ys] (str/split line #"-")
            x (parse-long x)
            ys (into #{} (map parse-long) (str/split ys #","))]
        (reduce
          (fn [g y]
            (update g y (fnil conj #{}) x))
          (update g x (fnil into #{}) ys)
          ys)))
    {}
    (str/split-lines instructions)))


;; part 1 can be solved by repeatedly removing all nodes that have less than 4
;; neighbors until a single node (the middle one) remains
(defn prune
  [graph]
  (as->
    graph g
    (remove #(< (count (val %)) 4) g)
    (into
      {}
      (map (fn [[k vs]]
             [k (into #{} (keep (set (keys g))) vs)]))
      g)))


(defn corner
  [graph]
  (last
    (keys
      (filter
        #(= 2 (count (val %)))
        graph))))


(defn step
  [graph row seen]
  (let [neighbors (remove seen (graph (last row)))]
    (when (< 1 (count neighbors))
      (->> neighbors
           (filter
             (fn find-step
               [n]
               (<= (count (remove seen (graph n))) 2)))
           (first)))))


(defn fill
  [graph]
  (let [start (corner graph)
        first-step (first (graph start))
        top (loop [row [start first-step], seen #{start first-step}]
              (if-let [next-step (step graph row seen)]
                (recur
                  (conj row next-step)
                  (conj seen next-step))
                row))
        width (count top)]
    (loop [m [top], seen (set top), x 0, y 1]
      (cond
        (and (zero? x) (= y width)) m
        (= x width)    (recur m seen 0 (inc y))

        :else
        (let [above (get-in m [(dec y) x])
              n (first (remove seen (graph above)))]
          (recur
            (update m y (fnil conj []) n)
            (conj seen n)
            (inc x)
            y))))))


(defn find-coord
  [m n]
  (->> m
       (keep-indexed
         (fn [i ^PersistentVector v]
           (let [idx (.indexOf v n)]
             (when (not= -1 idx)
               [i idx]))))
       (first)))


(defn flip
  [grid]
  (mapv
    (comp vec reverse)
    grid))


(defn rotate
  [grid]
  (let [width (count grid)]
    (mapv
      (fn [x]
        (mapv
          (fn [y]
            (get-in grid [y x]))
          (reverse (range width))))
      (range width))))


;; part 2


(comment
  (loop [graph (parse (slurp "input.txt"))]
    (if (= 1 (count graph))
      (first (keys graph))
      (recur (prune graph))))

  (def grid
    (fill (parse (slurp "input.txt"))))

  (def grid' (rotate grid))

  (find-coord grid' 1) ; [27 4]
  (find-coord grid' 2) ; [9 33]
  (find-coord grid' 3) ; [36 9]

  (find-coord grid' 2026) ; [21 27]


)
