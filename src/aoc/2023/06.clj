(ns aoc.2023.06
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def data (common/data))

;; ( t - v ) * v > s
;; (t - sqrt(t^2 - 4s))/2 < v < (t + sqrt(t^2 - 4 s))/2

(defn race->solutions
  [t s]
  (let [discriminant (Math/sqrt (- (* t t) (* 4 s)))]
    (- (int (Math/ceil (/ (+ t discriminant) 2)))
       (int (Math/floor (/ (- t discriminant) 2)))
       1)))

(defn part-1 []
  (->> data
       (map #(->> (str/split % #" +") (rest) (map parse-long)))
       (apply map race->solutions)
       (apply *)))

(defn part-2 []
  (->> (map #(parse-long (str/replace % #"[^\d]" "")) data)
       (apply race->solutions)))

(comment (part-1)
         (part-2)
         )
