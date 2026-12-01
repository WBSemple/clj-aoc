(ns aoc.2026.01
  (:require [aoc.common :as common]))

(def data (common/data))

(defn solution
  [most?]
  (->> (map ^[String] Integer/parseInt data)
       (frequencies)
       (sort-by last (if most? #(compare %2 %1) compare))
       (take 3)
       (transduce (map first) *)))

(comment
  (solution true)
  (solution false)
 )
