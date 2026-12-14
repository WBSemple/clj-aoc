(ns aoc.2026.10
  (:require [aoc.common :as common]
            [clojure.set :as set]
            [clojure.string :as str]))

(def data (common/data))

(def regions (into []
                   (comp (map str/trim)
                         (partition-by empty?)
                         (remove #{[""]}))
                   data))

(defn instruction-lengths
  [region]
  (let [{bots \@ shelters \S paths \.} (reduce-kv
                                         (fn [acc y line]
                                           (reduce-kv
                                             (fn [acc x char]
                                               (update acc char (fnil conj #{}) [x y]))
                                             acc
                                             (vec line)))
                                         {}
                                         region)
        traversables (set/union shelters paths)]
    (mapv (fn [start]
            (loop [cursors      #{start}
                   distance     0
                   xy->distance {}]
              (if (some #(contains? shelters %) cursors)
                distance
                (recur (into #{}
                             (comp (mapcat (fn [[x y]] [[(inc x) y] [x (inc y)] [(dec x) y] [x (dec y)]]))
                                   (remove #(contains? xy->distance %))
                                   (filter #(contains? traversables %)))
                             cursors)
                       (inc distance)
                       (into xy->distance (map #(vector %1 distance)) cursors)))))
          bots)))

(comment
  (instruction-lengths ["###################"
                        "#@#...#@....#@....#"
                        "#.#.#.#.###.#.#####"
                        "#...#.#.#.#.#.#...#"
                        "#.#####.#.#.#.#.#.#"
                        "#....S#...#S#...#S#"
                        "###################"])

  (->> (map #(apply + (instruction-lengths %)) regions)
       (apply *))
  )
