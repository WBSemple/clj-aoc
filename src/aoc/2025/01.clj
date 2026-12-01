(ns aoc.2025.01
  (:require [aoc.common :as common]))

(def data (common/data))

(defn rotate
  [position instruction]
  (as-> (Integer/parseInt (subs instruction 1)) $
        ((if (= (first instruction) \L) - +) position $)
        (mod $ 100)))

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

(defn part-2
  [data]
  (loop [zeros 0
         position 50
         [instruction & remaining] data]
    (if instruction
      (let [new-position-raw (->> (Integer/parseInt (subs instruction 1))
                                  ((if (= (first instruction) \L) - +) position))
            times-crossed-zero (if (pos? new-position-raw)
                                 (quot new-position-raw 100)
                                 (cond-> (quot (abs new-position-raw) 100)
                                         (pos? position)
                                         (inc)))
            new-position (mod new-position-raw 100)]
        (recur (+ zeros times-crossed-zero)
               new-position
               remaining))
      zeros)))

(comment
  (rotate 50 "L68")
  (part-1 data)
  (part-2 data)
  )
