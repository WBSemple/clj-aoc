(ns aoc.2023.01
  (:require [aoc.common :as common]))

(def data (common/data))

(defn calibration-value
  [s]
  (->> (re-seq #"\d" s)
       ((juxt first last))
       (apply str)
       (Integer/parseInt)))

(defn part-1
  [input]
  (transduce (map calibration-value) + 0 input))

(def name->number
  {"one" 1
   "two" 2
   "three" 3
   "four" 4
   "five" 5
   "six" 6
   "seven" 7
   "eight" 8
   "nine" 9})

(def pattern-with-words
  (->> (keys name->number)
       (interpose \|)
       (apply str "\\d|")
       (format "(?=(%s))")
       (re-pattern)))

(defn calibration-value-with-words
  [s]
  (->> (re-seq pattern-with-words s)
       ((juxt first last))
       (map (comp #(name->number % %) second))
       (apply str)
       (Integer/parseInt)))

(defn part-2
  [input]
  (transduce (map calibration-value-with-words) + 0 input))

(comment (part-1 data)
         (part-2 data))
