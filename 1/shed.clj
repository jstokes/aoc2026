(ns shed
  (:require
    [clojure.string :as str]))


(defn solve
  [cmp input]
  (->> (frequencies input)
       (sort-by val cmp)
       (take 3)
       (keys)
       (apply *)))


;; part 1
(->>
  (slurp "input.txt")
  (str/split-lines)
  (map parse-long)
  (solve >))


;; part 2
(->>
  (slurp "input.txt")
  (str/split-lines)
  (map parse-long)
  (solve <))
