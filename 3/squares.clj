(ns squares
  (:require
    [clojure.string :as str]))


;; what defines a square
;; 4 points: 
;;  top left     (x    , y)
;;  top right    (x + z, y)
;;  bottom left  (x    , y - z)
;;  bottom right (x + z, y - z)

;; check each pair of points on each row to see if they form the top line of a square

;; #...#
;; .....
;; .....
;; .....
;; #...#


(defn squares
  [trees]
  (for [x (range (count trees))
        y (range (count (first trees)))
        z (range 1 (- (count (first trees)) y))
        :let [x1 (get-in trees [x y])
              x2 (get-in trees [(+ x z) y])
              y1 (get-in trees [x (+ y z)])
              y2 (get-in trees [(+ x z) (+ y z)])]
        :when (every? #{1} [x1 x2 y1 y2])]
    [x y z]))


(defn parse-trees
  [input]
  (->>
    input
    (str/split-lines)
    (mapv
      (fn parse-line
        [line]
        (mapv (fn [c] (case c \# 1 \. 0)) line)))))


(defn rotated-squares
  [trees]
  (let [height (count trees)
        width (count (first trees))]
    (for [x (range height)
          y (range width)
          z (range 1 (- width y))
          r (range (- z) z)
          :let [x1 (get-in trees [x y])
                x2 (get-in trees [(+ x r) (+ y z)])
                y1 (get-in trees [(+ x z) (- y r)])
                y2 (get-in trees [(+ (+ x z) r) (- (+ y z) r)])]
          :when (every? #{1} [x1 x2 y1 y2])]
      [x y z r])))


(count (squares (parse-trees (slurp "input.txt"))))
(count (rotated-squares (parse-trees (slurp "input.txt"))))
