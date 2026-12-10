(ns robot
  (:require
    [clojure.string :as str]))


(def input
  (str/trim
    "
###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################"))


(defn split-regions
  [input]
  (str/split input #"\n\n"))


;; for each robot in grid
;; BFS out to find shelters that are connected
;; - a set of possible paths per robot to a shelter


(defn width
  [input]
  (str/index-of input \newline))


(defn- idx->coord
  [width idx]
  (let [stride (inc width)]
    [(quot idx stride)
     (rem idx stride)]))


(defn- coord->idx
  [width [y x]]
  (+ x (* y (inc width))))


(defn- tile
  [region width pos]
  (get region (coord->idx width pos)))


(defn robots
  [region width]
  (->>
    (iterate
      (fn [n]
        (str/index-of region "@" (inc n)))
      -1)
    (drop 1)
    (take-while some?)
    (mapv
      (partial idx->coord width))))


(defn steps
  [region width [y x]]
  (into
    []
    (comp
      (map
        (fn [[offset-y offset-x]]
          [(+ y offset-y) (+ x offset-x)]))
      (filter
        (fn [[ny nx]]
          (and (nat-int? ny)
               (nat-int? nx)
               (< nx width)
               (#{\. \S \@} (tile region width [ny nx]))))))
    [[1 0] [0 1] [-1 0] [0 -1]]))


(defn- shelter-distances
  [region width start]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY [start 0])
         visited #{start}
         found {}]
    (if-let [[pos dist] (peek queue)]
      (let [found' (if (= \S (tile region width pos))
                     (assoc found pos dist)
                     found)
            next-pos (remove visited (steps region width pos))]
        (recur
          (into (pop queue) (map (fn [p] [p (inc dist)])) next-pos)
          (into visited next-pos)
          found'))
      found)))


;; note! this doesn't cover robot's shortest paths causing overlapping
;; shelter assignments. it doesn't come up in my input.
(defn instruction-counts
  [input]
  (->>
    (split-regions input)
    (map
      (fn [region]
        (let [w (width region)]
          (->>
            (robots region w)
            (map (partial shelter-distances region w))
            (map (comp (partial apply min) vals))
            (reduce +)))))
    (reduce *)))


(instruction-counts input)
(instruction-counts (slurp "input.txt"))
