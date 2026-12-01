(ns aoc.2026.01
  (:require [aoc.common :as common]))

(def data (common/data))


(defn part-1 []
  (->> (map ^[String] Integer/parseInt data)
       (frequencies)
       (sort-by last #(compare %2 %1))
       (take 3)
       (transduce (map first) *)))

(part-1)
