(ns aoc.2023.08
  (:require [aoc.common :as common]))

(def data (common/data))

(def network
  (->> (drop 2 data)
       (into {} (map #((juxt first (comp vec rest)) (re-seq #"\w+" %))))))

(defn part-1 []
  (loop [[direction & directions] (cycle (first data))
         node "AAA"
         steps 0]
    (if (= "ZZZ" node)
      steps
      (recur directions
             (get-in network [node (case direction \L 0 \R 1)])
             (inc steps)))))

(comment (part-1)
         )
