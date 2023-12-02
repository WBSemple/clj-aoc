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

(comment (part-1 data))
