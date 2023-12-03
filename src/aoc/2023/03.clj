(ns aoc.2023.03
  (:require [aoc.common :as common]
            [clojure.math.combinatorics :refer [cartesian-product]]))

(def data (common/data))

(defn numeral?
  [character]
  (<= 48 (int character) 57))

(defn part?
  [character]
  (not (or (= \. character)
           (numeral? character))))

(defn cog?
  [character]
  (= \* character))

(defn line->symbol-indexes
  [symbol-pred line]
  (->> (map-indexed vector line)
       (keep (fn [[x character]] (when (symbol-pred character) x)))
       (set)))

(defn coordinates->symbol?-fn
  [symbol-pred input]
  (let [y->xs (into {} (map-indexed (fn [y line]
                                      [y (line->symbol-indexes symbol-pred line)])
                                    input))]
    (fn [x y] (some-> (y->xs y)
                      (contains? x)))))

(defn line->indexed-numeral-groups
  [line]
  (->> (map-indexed vector line)
       (partition-by (comp numeral? last))
       (filter #(numeral? (last (first %))))))

(defn part-number-adjacent-coordinates
  [y indexed-numerals]
  (cartesian-product (range (-> indexed-numerals first first dec)
                            (-> indexed-numerals last first (+ 2)))
                     (range (dec y)
                            (+ y 2))))

(defn indexed-numerals->int
  [indexed-numerals]
  (Integer/parseInt (apply str (map last indexed-numerals))))

(defn line->part-numbers
  [coordinates->part? y line]
  (keep (fn [indexed-numerals]
          (when (->> (part-number-adjacent-coordinates y indexed-numerals)
                     (some (fn [[x y]] (coordinates->part? x y))))
            (indexed-numerals->int indexed-numerals)))
        (line->indexed-numeral-groups line)))

(defn part-1
  [input]
  (let [coordinates->part? (coordinates->symbol?-fn part? input)]
    (transduce (map-indexed (fn [y line] (apply + (line->part-numbers coordinates->part? y line)))) + input)))

(defn line->cog-numbers
  [coordinates->cog? y line]
  (->> (line->indexed-numeral-groups line)
       (transduce (map (fn [indexed-numerals]
                         (let [part-number (indexed-numerals->int indexed-numerals)]
                           (->> (part-number-adjacent-coordinates y indexed-numerals)
                                (reduce (fn [acc [x y]]
                                          (cond-> acc
                                                  (coordinates->cog? x y)
                                                  (update [x y] conj part-number)))
                                        {})))))
                  (partial merge-with concat))))

(defn part-2
  [input]
  (let [coordinates->cog? (coordinates->symbol?-fn cog? input)
        cog-numbers (transduce (map-indexed (fn [y line] (line->cog-numbers coordinates->cog? y line)))
                               (partial merge-with concat)
                               input)]
    (transduce (comp (map last)
                     (filter #(= 2 (count %)))
                     (map #(apply * %)))
               + cog-numbers)))

(comment (part-1 data)
         (part-2 data))
