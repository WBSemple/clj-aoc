(ns aoc.2023.08
  (:require [aoc.common :as common]
            [clojure.string :as str]
            [clojure.math.numeric-tower :refer [lcm]]))

(def data (common/data))

(def network
  (->> (drop 2 data)
       (into {} (map #((juxt first (comp vec rest)) (re-seq #"\w+" %))))))

(defn next-node
  [node direction]
  (get-in network [node (case direction \L 0 \R 1)]))

(defn node-distance
  [start pred]
  (loop [[direction & directions] (cycle (first data))
         node start
         steps 0]
    (if (and (pred node) (pos? steps))
      [node steps]
      (recur directions (next-node node direction) (inc steps)))))

(defn part-1 []
  (last (node-distance "AAA" #(= % "ZZZ"))))

(defn part-2 []
  (transduce (comp (filter #(str/ends-with? % "A"))
                   (map (fn [start] (last (node-distance start #(str/ends-with? % "Z"))))))
             (fn ([] 1) ([a] a) ([a b] (lcm a b)))
             (keys network)))

(comment (part-1)
         (part-2)

         (->> (filter #(str/ends-with? % "A") (keys network))
              (every? (fn [start]
                        (let [[end steps] (node-distance start #(str/ends-with? % "Z"))]
                          (and (= [end steps] (node-distance end #(= % end)))
                               (zero? (rem steps (count (first data)))))))))
         )
