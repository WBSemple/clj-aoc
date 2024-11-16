(ns aoc.2023.06
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def races
  (->> (common/data)
       (map #(->> (str/split % #" +")
                  (rest)
                  (map ^[String] Integer/parseInt)))
       (apply mapv vector)))

;; ( t - v ) * v > s
;; (t - sqrt(t^2 - 4s))/2 < v < (t + sqrt(t^2 - 4 s))/2

(defn race->solutions
  [[t s]]
  (let [t2-4s (Math/sqrt (- (* t t) (* 4 s)))]
    (- (int (Math/ceil (/ (+ t t2-4s) 2)))
       (int (Math/floor (/ (- t t2-4s) 2)))
       1)))

(defn part-1 []
  (apply * (map race->solutions races)))

(comment (part-1)
         )
