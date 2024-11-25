(ns aoc.2023.09
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def data (map #(map ^[String] Integer/parseInt (str/split % #" "))
               (common/data)))

(defn steps
  [xs]
  (map - (rest xs) xs))

(defn next-value
  [xs]
  (transduce (comp (take-while #(not (every? zero? %)))
                   (map last))
             +
             (iterate steps xs)))

(defn part-1 []
  (transduce (map next-value) + data))

(defn previous-value
  [xs]
  (->> (iterate steps xs)
       (take-while #(not (every? zero? %)))
       (map first)
       (reverse)
       (reduce #(- %2 %1))))

(defn part-2 []
  (transduce (map previous-value) + data))

(comment (part-1)
         (part-2))
