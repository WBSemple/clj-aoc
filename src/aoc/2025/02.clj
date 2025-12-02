(ns aoc.2025.02
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def data (first (common/data)))

(defn- repeated-sequence?
  [id]
  (let [s (str id)
        length (count s)]
    (and (even? length)
         (apply = (split-at (/ length 2) s)))))

(defn part-1
  [data]
  (transduce (comp (map #(mapv ^[String] Long/parseLong (str/split % #"-")))
                   (mapcat (fn [[start end]] (range start (inc end))))
                   (filter repeated-sequence?))
             +
             (str/split data #",")))


(comment
  (part-1 data)
  )
