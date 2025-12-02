(ns aoc.2025.01
  (:require [aoc.common :as common]))

(def data (common/data))

(defn rotate
  [position instruction]
  (-> ((if (= (first instruction) \L) - +) position (Integer/parseInt (subs instruction 1)))
      (mod 100)))

(defn part-1
  [data]
  (loop [zeros 0
         position 50
         [instruction & remaining] data]
    (if instruction
      (let [new-position (rotate position instruction)]
        (recur (cond-> zeros (zero? new-position) inc)
               new-position
               remaining))
      zeros)))

(comment
  (rotate 50 "L68")
  (part-1 data)
  )
