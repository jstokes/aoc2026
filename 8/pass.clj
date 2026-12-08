(ns pass
  (:require
    [clojure.string :as str]))


(defn gen
  [seed start len]
  (let [end (+ start len)]
    (loop [pw seed, n 1]
      (if (< end (count pw))
        (subs pw (dec start) (dec end))
        (let [suffix (str/reverse (subs pw (dec n) (dec (+ n n))))]
          (recur (str pw suffix) (inc n)))))))
