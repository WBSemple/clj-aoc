(ns aoc.2026.03
  (:require [aoc.common :as common]))

(def data (common/data))

(def tree-coords (into #{}
                       (comp (map-indexed (fn [y row]
                                            (keep-indexed (fn [x ch]
                                                            (when (= ch \#) [x y]))
                                                          row)))
                             cat)
                       data))

(defn total-squares []
  (count (for [[x1 y1] tree-coords
               [x2 y2] tree-coords
               :when (and (= (- x2 x1) (- y2 y1))
                          (> x2 x1)
                          (> y2 y1)
                          (tree-coords [x1 y2])
                          (tree-coords [x2 y1]))]
           true)))

(comment
  (total-squares)
  )
