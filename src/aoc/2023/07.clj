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

(defn sum-winnings
  [rank-fn]
  (->> data
       (map #(str/split % #" "))
       (sort-by (comp rank-fn first))
       (transduce (map-indexed (fn [idx [_hand bid]] (* (inc idx) (Integer/parseInt bid))))
                  +)))

(defn part-1 []
  (sum-winnings (juxt hand-type hand-strengths)))

(def card->strength-j
  (assoc card->strength \J 0))

(defn hand-strengths-j
  [hand]
  (mapv card->strength-j hand))

(defn hand-type-j
  [hand]
  (let [without-jokers (remove #{\J} hand)
        n-jokers (- 5 (count without-jokers))]
    (-> (hand-type without-jokers)
        (update 0 + n-jokers))))

(defn part-2 []
  (sum-winnings (juxt hand-type-j hand-strengths-j)))

(comment (part-1)
         (part-2)
         )
