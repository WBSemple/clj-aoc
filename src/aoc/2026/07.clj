(ns aoc.2026.07
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def data (common/data))

(def location->description (into {} (map #(str/split % #" is ")) data))

(defn locate
  [location]
  (let [description (location->description location)]
    (or (when-let [[_ x y] (re-find #"at (\d+),(\d+)" description)]
          [(parse-long x) (parse-long y)])
        (when-let [[_ dx dy from] (re-find #"([+\-]\d+),([+\-]\d+) from (\w+)" description)]
          (mapv + [(parse-long dx) (parse-long dy)] (locate from)))
        (when-let [[_ a b] (re-find #"between (\w+) and (\w+)" description)]
          (mapv #(/ (+ %1 %2) 2) (locate a) (locate b))))))

(comment
  (locate "SHOVEL")
  )
