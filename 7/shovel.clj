(ns shovel
  (:require
    [clojure.string :as str]))


(def instructions
  "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")


(defn- parse-line
  [line]
  (cond
    (str/includes? line "is at")
    (let [[id coord-str] (str/split line #" is at ")]
      [id [:coord (mapv parse-long (str/split coord-str #","))]])

    (str/includes? line "is between")
    (let [[id between-ids] (str/split line #" is between ")]
      [id [:between (str/split between-ids #" and ")]])

    (str/includes? line "from")
    (let [[prefix from] (str/split line #" from ")
          [id offset] (str/split prefix #" is ")]
      [id [:offset (mapv parse-long (str/split offset #",")) from]])))


(defn parse-instructions
  [instructions]
  (into {} (map parse-line) (str/split-lines instructions)))


(defn offset
  [[x1 y1] [x2 y2]]
  [(+ x1 x2) (+ y1 y2)])


(defn between
  [[x1 y1] [x2 y2]]
  [(/ (+ x1 x2) 2)
   (/ (+ y1 y2) 2)])


(defn resolve
  [id instructions]
  (let [loc (instructions id)]
    (case (first loc)
      :coord (last loc)
      :offset (offset (second loc) (resolve (last loc) instructions))
      :between (let [[a b] (last loc)]
                 (between
                   (resolve a instructions)
                   (resolve b instructions)))
      (throw (ex-info "Don't know how to resolve"
                      {:instructions instructions
                       :id id
                       :loc (get instructions id)})))))


;; part 2

(defn add-coeff
  [coeffs v delta]
  (let [x (+ (get coeffs v 0) delta)]
    (if (zero? x)
      (dissoc coeffs v)
      (assoc coeffs v x))))


(defn add-coeffs
  [coeffs & kvs]
  (reduce (fn [cs [v delta]]
            (add-coeff cs v delta))
          coeffs
          (partition 2 kvs)))


(defn- parse-equation
  [line]
  (cond
    (str/includes? line "is at")
    (let [[id coord-str] (str/split line #" is at ")
          [x y] (mapv parse-long (str/split coord-str #","))]
      ;; 1*id = (x, y)
      {:coeffs {id 1} :x x :y y})

    (str/includes? line "is between")
    (let [[id between-ids] (str/split line #" is between ")
          [a b] (str/split between-ids #" and ")]
      ;; 2*id - a - b = (0, 0)
      {:coeffs (add-coeffs {} id 2, a -1, b -1)
       :x 0
       :y 0})

    (str/includes? line "from")
    (let [[prefix from] (str/split line #" from ")
          [id offset-str] (str/split prefix #" is ")
          [dx dy] (mapv parse-long (str/split offset-str #","))]
      ;; id - from = (dx, dy)
      {:coeffs (add-coeffs {} id 1, from -1)
       :x dx
       :y dy})))


(defn- scale-eq
  [{:keys [coeffs x y]} divisor]
  {:coeffs (update-vals coeffs #(/ % divisor))
   :x (/ x divisor)
   :y (/ y divisor)})


(defn- subtract-eq
  [eq pivot-eq factor]
  {:coeffs (reduce-kv (fn [cs v c]
                        (add-coeff cs v (- (* factor c))))
                      (:coeffs eq)
                      (:coeffs pivot-eq))
   :x (- (:x eq) (* factor (:x pivot-eq)))
   :y (- (:y eq) (* factor (:y pivot-eq)))})


(defn- pick-pivot
  [coeffs target]
  (let [others (dissoc coeffs target)]
    (if (seq others)
      (reduce (fn [a b] (if (neg? (compare a b)) a b)) (keys others))
      target)))


(defn- insert-equation
  [pivots eq target]
  (loop [eq eq]
    (if (empty? (:coeffs eq))
      pivots
      (let [pv (pick-pivot (:coeffs eq) target)
            c  (get-in eq [:coeffs pv])]
        (if-let [pivot-eq (get pivots pv)]
          (recur (subtract-eq eq pivot-eq c))
          (assoc pivots pv (scale-eq eq c)))))))


(defn solve-for
  [target input]
  (let [equations (map parse-equation (str/split-lines input))
        pivots (reduce #(insert-equation %1 %2 target) {} equations)
        {:keys [x y]} (get pivots target)]
    [x y]))


(solve-for "X" (slurp "input.txt"))
