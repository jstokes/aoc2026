(ns warehouse
  (:require
    [clojure.string :as str]))


;; acc = acc + 48 if acc < 460
;; acc = 1538 - acc
;; acc = 2109 - acc if acc > 1055
;; acc = acc + 513
;; acc = acc + -8 if acc > 1554
;; acc = 3937 - acc
;; acc = 4773 - acc if acc > 2385
;; acc = acc + 1 if acc > 2380
;; acc = 4765 - acc if acc < 2382
;; acc = acc + -1 if acc < 2384
;; acc = 4769 - acc if acc < 2385
;; acc = acc + -359

(def input
  "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359")


(defn- extract
  [line]
  (zipmap
    [:x :sign :y :pred :cmp]
    (rest
      (re-find #"acc = (\S+) ([+-]) (\S+)(?: if acc ([<>]) (\S+))?" line))))


(defn run
  [input]
  (reduce
    (fn [acc line]
      (let [{:keys [x sign y pred cmp]} (extract line)
            sign (if (= sign "-") - +)]
        (extract line)
        (if (or (not pred)
                (if (= pred ">")
                  (< (parse-long cmp) acc)
                  (< acc (parse-long cmp))))
          (if (= "acc" x)
            (sign acc (parse-long y))
            (sign (parse-long x) acc))
          acc)))
    2026
    (str/split-lines input)))


(run (slurp "input.txt"))
