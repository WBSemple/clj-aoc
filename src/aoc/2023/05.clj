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

(comment (part-1)
         )
