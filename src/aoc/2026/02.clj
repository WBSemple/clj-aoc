(ns aoc.2026.02
  (:require [aoc.common :as common]))

(def data (common/data))

(def waypoint->position {\r 0 \o 1 \y 2 \g 3 \b 4 \v 5})
(def n-waypoints (count waypoint->position))

(defn distance
  [from-position to-position]
  (if (= from-position to-position)
    n-waypoints
    (mod (- to-position from-position) n-waypoints)))

(defn total-distance
  [program]
  (reduce (fn [so-far next-waypoint]
            (+ so-far (distance (mod so-far n-waypoints) (waypoint->position next-waypoint))))
          0
          program))

(comment
  (total-distance "obbvb")
  (total-distance "roygbv")
  (total-distance "vbgyor")
  (total-distance "vvvvvv")
  (total-distance (first data))
  )

(defn max-distance
  [program]
  (total-distance (sort-by #(distance 0 (waypoint->position %)) #(compare %2 %1) program)))

(comment
  (max-distance "rybryb")
  (max-distance "vrvbvg")
  (max-distance "groovyyoyo")
  (max-distance "roygbvroygbvroygbv")
  (max-distance (first data))
  )
