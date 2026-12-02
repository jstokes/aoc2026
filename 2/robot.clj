(ns robot)


(def colors
  [\r \o \y \g \b \v])


(def color-idx
  (zipmap colors (range)))


(defn- step
  [from to]
  (let [x (get color-idx from)
        y (get color-idx to)]
    (cond
      (not (and x y)) 0
      (= x y) (count colors)
      (< x y) (- y x)
      :else (+ (- y x) (count colors)))))


(defn walk
  [input]
  (loop [curr \r, [color & rst] input, total 0]
    (if-not color
      total
      (recur color rst (+ total (step curr color))))))


(defn walk-longer
  [input]
  (let [available (select-keys
                    (frequencies input)
                    colors)]
    (loop [curr \r, available available, total 0]
      (if (empty? available)
        total
        (let [next-color (apply max-key (partial step curr) (keys available))]
          (recur
            next-color
            (dissoc available next-color)
            (+ total
               (step curr next-color)
               (* (count colors) (dec (available next-color))))))))))


(comment
  (walk-longer (slurp "input.txt"))

  (walk (slurp "input.txt"))

  colors
  
  )
