(ns aoc.2026.09
  (:require [aoc.common :as common]
            [clojure.set :as set]
            [clojure.string :as str]))

(def data (common/data))

(defn print-board
  [board]
  (run! #(-> (apply str %)
             (str/replace \. \·)
             (str/replace \7 \┐)
             (str/replace \F \┌)
             (str/replace \L \└)
             (str/replace \J \┘)
             (str/replace \- \─)
             (str/replace \| \│)
             (println))
        board))

(def opposite {:left :right
               :right :left
               :up :down
               :down :up})

(def shape->connections
  {\| #{:up :down}
   \J #{:up :left}
   \L #{:up :right}
   \7 #{:down :left}
   \F #{:down :right}
   \- #{:left :right}})

(def connections->shape
  (into {} (map (juxt second first)) shape->connections))

(defn move
  [[y x] direction]
  (case direction
    :up [(dec y) x]
    :down [(inc y) x]
    :left [y (dec x)]
    :right [y (inc x)]))

(defn neighbours
  [cursor]
  (into {} (map (juxt identity #(move cursor %))) [:up :down :left :right]))

(defn categorise-directions
  [board direction->yx]
  (reduce (fn [acc [direction yx]]
            (let [shape (get-in board yx)]
              (update acc
                      (cond (= shape \.)
                            :damaged
                            (-> (shape->connections shape)
                                (contains? (opposite direction)))
                            :connecting
                            :else
                            :blocking)
                      (fnil conj #{})
                      direction)))
          {}
          direction->yx))

(defn trace-line
  [board start direction]
  (loop [cursor   (move start direction)
         approach (opposite direction)]
    (when-not (= start cursor)
      (when-let [shape (get-in board cursor)]
        (if-let [connections (shape->connections shape)]
          (let [direction (first (disj connections approach))]
            (recur (move cursor direction) (opposite direction)))
          cursor)))))

(defn fill-board
  [board & full?]
  (let [height (count board)
        width  (count (first board))]
    (loop [board    (mapv vec board)
           to-check (into #{}
                          (filter #(= \. (get-in board %)))
                          (for [y (range height)
                                x (range width)]
                            [y x]))]
      (if (empty? to-check)
        board
        (let [cursor        (first to-check)
              direction->yx (neighbours cursor)
              {:keys [connecting blocking damaged]} (categorise-directions board direction->yx)]
          (if-let [shape (cond (= (count connecting) 2)
                               (connections->shape connecting)
                               (= (count blocking) 2)
                               (connections->shape (set/difference #{:up :down :left :right} blocking)))]
            (recur (assoc-in board cursor shape)
                   (-> (disj to-check cursor)
                       (into (map direction->yx) damaged)
                       (cond-> full? (into (keep #(trace-line board cursor %)) connecting))))
            (if (and full? (= (count damaged) 2))
              (let [looping-yx (trace-line board cursor (first connecting))]
                (if-let [looping-direction (get (into {} (map #(vector (direction->yx %) %)) damaged)
                                                looping-yx)]
                  (let [direction (first (disj damaged looping-direction))
                        shape     (connections->shape (conj connecting direction))]
                    (recur (assoc-in board cursor shape)
                           (conj (disj to-check cursor)
                                 looping-yx
                                 (move cursor direction))))
                  (recur board (disj to-check cursor))))
              (recur board (disj to-check cursor)))))))))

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
  (print-board (fill-board data))
  (board-print-time (fill-board data))
  (print-board (fill-board data true))
  (board-print-time (fill-board data true))
  )
