(ns aoc.2023.04
  (:require [aoc.common :as common]
            [clojure.math.numeric-tower :refer [expt]]
            [clojure.set :as set]
            [clojure.string :as string]))

(def data (common/data))

(defn parse-numbers
  [s]
  (map #(Integer/parseInt %) (string/split s #"\s+")))

(defn line->card-matches
  [line]
  (->> (re-find #": +([\d ]+) \| +([\d ]+)" line)
       (rest)
       (map (comp set parse-numbers))
       (apply set/intersection)
       (count)))

(defn line->card-score
  [line]
  (let [card-matches (line->card-matches line)]
    (cond-> card-matches
            (pos? card-matches)
            (->> (dec)
                 (expt 2)))))

(defn part-1
  [input]
  (transduce (map line->card-score) + input))

(defn part-2
  [input]
  (loop [[[card copies] & remaining] (mapv #(vector % 1) input)
         score 0]
    (if (empty? remaining)
      (+ score copies)
      (let [card-matches (line->card-matches card)]
        (-> (reduce #(update-in %1 [%2 1] + copies) (vec remaining) (range 0 card-matches))
            (recur (+ score copies)))))))

(comment (part-1 data)
         (part-2 data))

