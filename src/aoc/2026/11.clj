(ns aoc.2026.11
  (:require [aoc.common :as common]))

(def data (common/data))

(defn subtract?
  [instruction]
  (= " - " (re-find #" [\-\+] " instruction)))

(defn evaluate
  [acc instruction]
  (let [[addend comparand] (mapv parse-long (re-seq #"[\-\+]?\d+" instruction))]
    (if (or (nil? comparand)
            ((if (re-find #"<" instruction) < >) acc comparand))
      (if (subtract? instruction)
        (- addend acc)
        (+ acc addend))
      acc)))

(defn squash-ranges
  [ranges]
  (->> ranges
       (sort-by first)
       (reduce (fn [acc [from to]]
                 (if-let [[prev-from prev-to] (peek acc)]
                   (if (<= from (inc prev-to))
                     (conj (pop acc) [prev-from (max prev-to to)])
                     (conj acc [from to]))
                   [[from to]]))
               [])))

(defn devaluate
  [ranges instruction]
  (let [[addend comparand] (mapv parse-long (re-seq #"[\-\+]?\d+" instruction))
        invert (if (subtract? instruction)
                 (fn [[from to]] [(- addend to) (- addend from)])
                 (fn [[from to]] [(- from addend) (- to addend)]))]
    (if comparand
      (let [less-than? (re-find #"<" instruction)]
        (squash-ranges
          (into []
                (mapcat (fn [[from to]]
                          (let [[inverse-from inverse-to] (invert [from to])]
                           (if less-than?
                             (cond-> []
                                     (<= comparand to)
                                     (conj [(max comparand from) to])
                                     (< inverse-from comparand)
                                     (conj [inverse-from (min inverse-to (dec comparand))]))
                             (cond-> []
                                     (<= from comparand)
                                     (conj [from (min comparand to)])
                                     (< comparand inverse-to)
                                     (conj [(max inverse-from (inc comparand)) inverse-to]))))))
                ranges)))
      (mapv invert ranges))))

(comment
  (reduce evaluate 2026 data)
  (->> (reduce devaluate [[2026 2026]] (reverse data))
       (transduce (map (fn [[from to]] (inc (- to from)))) +))
  )
