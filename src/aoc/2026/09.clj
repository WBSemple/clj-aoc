(ns aoc.2026.09
  (:require [aoc.common :as common]
            [clojure.set :as set]))

(def input (mapv vec (common/data)))

(defn print-board
  [board]
  (run! #(apply println %) board))

(def direction->connecting-shapes
  {:up #{\| \7 \F}
   :down #{\| \J \L}
   :left #{\- \F \L}
   :right #{\- \7 \J}})

(def connections->shape
  {#{:up :down} \|
   #{:up :left} \J
   #{:up :right} \L
   #{:down :left} \7
   #{:down :right} \F
   #{:left :right} \-})

(defn fill-board
  [board]
  (let [height (count board)
        width  (count (first board))]
    (loop [board    board
           to-check (into #{}
                          (filter #(= \. (get-in board %)))
                          (for [y (range height)
                                x (range width)]
                            [y x]))]
      (if (empty? to-check)
        board
        (let [[y x :as cursor] (first to-check)
              direction->coords {:up [(dec y) x]
                                 :down [(inc y) x]
                                 :left [y (dec x)]
                                 :right [y (inc x)]}
              {:keys [connecting blocking damaged]
               :as _->directions} (reduce (fn [acc [direction coords]]
                                            (let [shape (get-in board coords)]
                                              (update acc
                                                      (cond (= shape \.)
                                                            :damaged
                                                            (-> (direction->connecting-shapes direction)
                                                                (contains? shape))
                                                            :connecting
                                                            :else
                                                            :blocking)
                                                      (fnil conj #{})
                                                      direction)))
                                          {}
                                          direction->coords)
              shape             (cond (= (count connecting) 2)
                                      (connections->shape connecting)
                                      (= (count blocking) 2)
                                      (connections->shape (set/difference #{:up :down :left :right} blocking)))]
          (if shape
            (recur (assoc-in board cursor shape) (into (disj to-check cursor) (map direction->coords) damaged))
            (recur board (disj to-check cursor))))))))

(def shape->base-print-time
  {\| 2
   \- 3
   \F 5
   \7 7
   \L 11
   \J 13})

(defn tile-print-time
  [shape y x]
  (* (shape->base-print-time shape)
     (+ 1 y (* x 1000))))

(defn row-print-time
  [row y]
  (transduce (keep-indexed (fn [x shape]
                             (when (contains? shape->base-print-time shape)
                               (tile-print-time shape y x))))
             +
             row))

(defn board-print-time
  [board]
  (transduce (map-indexed (fn [y row]
                            (row-print-time row y)))
             +
             board))

(comment
  (print-board (fill-board input))
  (board-print-time (fill-board input))
  )
