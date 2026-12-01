(ns aoc.2023.02
  (:require [aoc.common :as common]))

(def data (common/data))

(def colour->max-cubes
  {"red" 12
   "green" 13
   "blue" 14})

(defn valid-game-id
  [line]
  (when (every? (fn [[_ n colour]]
                  (<= (Integer/parseInt n) (colour->max-cubes colour)))
                (re-seq #"(\d+) (\w+)" line))
    (Integer/parseInt (re-find #"(?<=^Game )\d+" line))))

(defn part-1
  [input]
  (transduce (keep valid-game-id) + input))

(defn game-power
  [line]
  (let [min-game-cubes (reduce (fn [acc [_ n colour]]
                                 (update acc colour (fnil max 0) (Integer/parseInt n)))
                               {}
                               (re-seq #"(\d+) (\w+)" line))]
    (apply * (vals min-game-cubes))))

(defn part-2
  [input]
  (transduce (map game-power) + input))

(comment (part-1 data)
         (part-2 data))
