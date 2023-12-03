(ns aoc.2023.03
  (:require [aoc.common :as common]
            [clojure.math.combinatorics :refer [cartesian-product]]))

(def data (common/data))

(def test-data
  ["467..114.."
   "...*......"
   "..35..633."
   "......#..."
   "617*......"
   ".....+.58."
   "..592....."
   "......755."
   "...$.*...."
   ".664.598.."])

(defn numeral?
  [character]
  (<= 48 (int character) 57))

(defn schematic-symbol?
  [character]
  (not (or (= \. character)
           (numeral? character))))

(defn line->symbol-indexes
  [line]
  (->> (map-indexed vector line)
       (keep (fn [[x character]] (when (schematic-symbol? character) x)))
       (set)))

(defn line-part-numbers
  [y->symbol-indexes y line]
  (->> (map-indexed vector line)
       (partition-by (comp numeral? last))
       (keep (fn [token]
               (when (and (numeral? (last (first token)))
                          (->> (cartesian-product (range (-> token first first dec)
                                                         (-> token last first (+ 2)))
                                                  (range (dec y)
                                                         (+ y 2)))
                               (some (fn [[x y]] (some-> (y->symbol-indexes y)
                                                         (contains? x))))))
                 (Integer/parseInt (apply str (map last token))))))))

(defn part-1
  [input]
  (let [y->symbol-indexes (into {} (map-indexed (fn [y line]
                                                  [y (line->symbol-indexes line)])
                                                input))]
    (transduce (map-indexed (fn [y line] (apply + (line-part-numbers y->symbol-indexes y line)))) + input)))

(comment (part-1 data))
