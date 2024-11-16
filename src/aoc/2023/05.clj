(ns aoc.2023.05
  (:require [aoc.common :as common]
            [clojure.string :as str]
            [com.dean.interval-tree.core :refer [interval-map]]))

(def data (common/data))

(defn- spaced
  [s]
  (str/split s #" "))

(def seeds (map ^[String] Long/parseLong (rest (spaced (first data)))))

(defn section->interval-map
  [section]
  (->> (rest section)
       (into {} (map (fn [s]
                       (let [[dest-start src-start len] (map ^[String] Long/parseLong (spaced s))]
                         [[src-start (+ src-start len -1)] (- dest-start src-start)]))))
       (interval-map)))

(def mappings (into []
                    (comp (partition-by empty?)
                          (remove #{[""]})
                          (map section->interval-map))
                    (rest data)))

(defn seed->location
  [seed]
  (reduce (fn [i i->offset]
            (if-let [[offset] (i->offset i)]
              (+ i offset)
              i))
          seed
          mappings))

(defn part-1 []
  (apply min (map seed->location seeds)))

(defn shift-range
  [[x1 x2] mapping]
  (loop [x1 x1
         mapping mapping
         acc []]
    (if (> x1 x2)
      acc
      (let [[[y1 y2] offset] (first mapping)]
        (cond (or (nil? y1) (< x2 y1))
              (conj acc [x1 x2])

              (< y2 x1)
              (recur x1 (rest mapping) acc)

              (< x1 (dec y1))
              (recur y1 mapping (conj acc [x1 (dec y1)]))

              :else
              (let [z2 (min x2 y2)]
                (recur (inc z2) mapping (conj acc [(+ x1 offset) (+ z2 offset)]))))))))

(defn part-2 []
  (let [mappings (mapv #(sort-by ffirst %) mappings)
        seed-ranges (->> (partition 2 seeds)
                         (mapv (fn [[start len]]
                                 [start (+ start len)])))]
    (->> (reduce
           (fn [ranges mapping]
             (mapcat #(shift-range % mapping) ranges))
           seed-ranges
           mappings)
         (map first)
         (reduce min))))

(comment (part-1)
         (part-2)
         )
