(ns ice-cream
  (:require
    [clojure.set :as set]
    [clojure.string :as str]))


;; # is an obstruction; no traces can pass through this tile.
;; . is a damaged trace. A trace clearly was supposed to be here, but you can't tell what shape it needs to be.
;; | is a vertical trace. It connects to the tiles above and below it.
;; - is a horizontal trace. It connects to its left and right.
;; The last four types of tiles are all corner-shaped traces:
;;  F connects to the tile below it and the tile to the right.
;;  7 connects to the tile below it and the tile to the left.
;;  L connects to the tile above it and the tile to the right.
;;  J connects to the tile above it and the tile to the left.


(def input
  "...#..
......
F...F.
L..7..
......
...#..")


(def expected
  "F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ")


(defn parse-board
  [input]
  (mapv vec (str/split-lines input)))


(def dirs->trace
  {#{:up :down} \|
   #{:up :right} \L
   #{:up :left} \J
   #{:down :right} \F
   #{:down :left} \7
   #{:left :right} \-})


(def trace->dirs (set/map-invert dirs->trace))


(defn- trace
  [neighbors]
  (or (dirs->trace
        (into
          #{}
          (comp (filter (comp #{:open} :state)) (map :dir))
          neighbors))
      (dirs->trace
        (into
          #{}
          (comp (filter (comp #{:open :unknown} :state)) (map :dir))
          neighbors))))


(defn state
  [v dir]
  (cond
    (= v \.) :unknown
    (contains? (trace->dirs v) dir) :open
    :else :closed))


(defn fill-trace
  [v up down left right]
  (if (not= v \.)
    v
    (let [up {:dir :up :state (state up :down)}
          down {:dir :down :state (state down :up)}
          left {:dir :left :state (state left :right)}
          right {:dir :right :state (state right :left)}]
      (or (trace #{up down left right}) v))))


(defn step-board
  [board]
  (reduce
    (fn [board [x y]]
      (let [v         (get-in board [y x])
            above     (get-in board [(dec y) x])
            below     (get-in board [(inc y) x])
            left      (get-in board [y (dec x)])
            right     (get-in board [y (inc x)])
            updated-v (fill-trace v above below left right)]
        (assoc-in board [y x] updated-v)))
    board
    (for [x (range (count (first board)))
          y (range (count board))]
      [x y])))


(defn fill-board
  [board]
  (let [next-board (step-board board)]
    (if (= board next-board)
      board
      (recur next-board))))


(defn print-cost
  [board]
  (reduce
    (fn [cost [x y]]
      (let [v (get-in board [y x])
            v-cost (case v
                     \| 2
                     \- 3
                     \F 5
                     \7 7
                     \L 11
                     \J 13
                     0)]
        (+ cost (* v-cost (+ 1 y (* 1000 x))))))
    0
    (for [x (range (count (first board)))
          y (range (count board))]
      [x y])))


(print-cost (fill-board (parse-board (slurp "input.txt"))))
(fill-board (parse-board input))
