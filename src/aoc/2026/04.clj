(ns aoc.2026.04
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def data (common/data))

(defn maybe-instruction
  [length barcode]
  (let [instruction (->> (partition length length (repeat \?) barcode)
                         (apply map #(let [chars (remove #{\?} %&)]
                                       (cond (empty? chars) \r
                                             (apply = chars) (first chars)))))]
    (when (every? some? instruction)
      (apply str instruction))))

(defn smallest-instruction
  [barcode]
  (some #(maybe-instruction % barcode) (range 1 (inc (count barcode)))))

(comment
  (smallest-instruction "rgbrgbrgbr")
  (smallest-instruction "?rv")
  (smallest-instruction "o??v???y")
  (smallest-instruction "??bg?v??")
  (smallest-instruction "??b?????")
  (smallest-instruction "???")
  (transduce (map (comp count smallest-instruction))
             +
             data)

  (count (smallest-instruction (str/join data)))
  )
