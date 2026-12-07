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

(defn raw-coords []
  (loop [last-lights #{}
         col         (reduce (fn [acc _]
                               (conj acc (->> (light->neighbours (peek acc))
                                              (some #(when (and (not= % (get acc (- (count acc) 2)))
                                                                (< (count (light->neighbours %)) 4))
                                                       %)))))
                             [corner (first (light->neighbours corner))]
                             (range 2 size))
         x           0
         coords      {}]
    (if (= (count coords) 4)
      coords
      (let [lights   (set col)
            next-col (mapv #(first (set/difference (light->neighbours %) last-lights lights)) col)]
        (recur lights next-col (inc x)
               (->> (set/intersection #{1 2 3 2026} lights)
                    (into coords (map #(vector % [x (.indexOf col %)])))))))))

(def target-coords {1 [47 30]
                    2 [29 59]
                    3 [56 35]})

(defn rotate
  [[x y]]
  [(- y) x])

(defn flip
  [[x y]]
  [(- x) y])

(defn triangulate-2026 []
  (let [raw          (raw-coords)
        rotations    (take 4 (iterate #(update-vals % rotate) raw))
        orientations (concat rotations (map #(update-vals % flip) rotations))]
    (some (fn [coords]
            (let [offset (mapv - (target-coords 1) (coords 1))
                  translate  #(mapv + % offset)]
              (when (and (= (translate (coords 2)) (target-coords 2))
                         (= (translate (coords 3)) (target-coords 3)))
                (translate (coords 2026)))))
          orientations)))

(comment
  (centre)
  (raw-coords)
  (triangulate-2026)
  )
