(ns barcodes
  (:require
    [clojure.string :as str]))


(def colors
  [\r \o \y \g \b \v])


(defn instruction-count
  "Returns the minimum instruction count to produce the given barcode. 
    bbbbbbbb => 1
    rgbrgbrg => 3"
  [barcode]
  (let [len (count barcode)]
    (->>
      (range 1 (inc len))
      (filter
        (fn check-prefix
          [prefix]
          (str/starts-with?
            (str/join (repeat (Math/ceil (/ len prefix)) (subs barcode 0 prefix)))
            barcode)))
      (first))))


(defn permutations
  [barcode]
  (if (str/index-of barcode \?)
    (->>
      colors
      (map (fn [c] (str/replace-first barcode \? c)))
      (mapcat permutations))
    [barcode]))


(defn minimum-instructions
  [barcode]
  (apply min (map instruction-count (permutations barcode))))


(defn minimum-instructions*
  [barcode]
  (->>
    (range 1 (inc (count barcode)))
    (filter
      (fn [step]
        (every?
          (fn position-good?
            [start]
            (<= (count
                  (into
                    #{}
                    (comp
                      (mapcat identity)
                      (remove #{\?}))
                    (partition-all 1 step (subs barcode start))))
                1))
          (range step))))
    (first)))


(minimum-instructions* "??bg?v??")


(comment
  (->> 
    (slurp "input.txt")
    (str/split-lines)
    (map minimum-instructions*)
    (reduce +))

  (->> 
    (slurp "input.txt")
    (str/split-lines)
    (str/join)
    (minimum-instructions*))

  "??bg?v??"

  
)
