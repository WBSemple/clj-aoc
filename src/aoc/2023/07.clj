(ns aoc.2023.07
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def data (common/data))

(def card->strength
  {\A 13 \K 12 \Q 11 \J 10 \T 9 \9 8 \8 7 \7 6 \6 5 \5 4 \4 3 \3 2 \2 1})

(defn hand-strengths
  [hand]
  (mapv card->strength hand))

(defn hand-type
  [hand]
  (vec (take 3 (concat (sort #(compare %2 %1) (vals (frequencies hand)))
                       (repeat 0)))))

(defn part-1 []
  (->> data
       (map #(str/split % #" "))
       (sort-by (comp (juxt hand-type hand-strengths) first))
       (transduce (map-indexed (fn [idx [_hand bid]] (* (inc idx) (Integer/parseInt bid))))
                  +)))

(comment (part-1)
         )
