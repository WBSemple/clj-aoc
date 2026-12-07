(ns aoc.2026.06
  (:require [aoc.common :as common]
            [clojure.set :as set]
            [clojure.string :as str]))

(def data (common/data))

(def light->neighbours
  (reduce (fn [acc row]
            (let [[light & connections] (map parse-long (str/split row #"[\-,]"))]
              (reduce (fn [acc connection]
                        (-> acc
                            (update light (fnil conj #{}) connection)
                            (update connection (fnil conj #{}) light)))
                      acc
                      connections)))
          {}
          data))

(def corner (some (fn [[light neighbours]] (when (= (count neighbours) 2) light)) light->neighbours))

(def size (int (Math/sqrt (count light->neighbours))))

(defn mutual-neighbour
  [a b used]
  (first (set/difference (set/intersection (light->neighbours a) (light->neighbours b))
                         used)))

(defn centre []
  (loop [used     #{corner}
         diagonal (vec (light->neighbours corner))
         times    2]
    (if (= times size)
      (first diagonal)
      (let [next-diagonal (mapv #(mutual-neighbour %1 %2 used) diagonal (subvec diagonal 1))]
        (recur (into used diagonal)
               (if (<= times (quot size 2))
                 (-> [(first (set/difference (light->neighbours (first diagonal))
                                             #{(first next-diagonal)}
                                             used))]
                     (into next-diagonal)
                     (conj (first (set/difference (light->neighbours (last diagonal))
                                                  #{(last next-diagonal)}
                                                  used))))
                 next-diagonal)
               (inc times))))))

(comment
  (centre)
  )
