(ns aoc.2026.11
  (:require [aoc.common :as common]))

(def data (common/data))

(defn evaluate
  [acc instruction]
  (let [[addend comparand] (mapv parse-long (re-seq #"[\-\+]?\d+" instruction))
        subtract? (= " - " (re-find #" [\-\+] " instruction))]
    (if (or (nil? comparand)
            ((if (re-find #"<" instruction) < >) acc comparand))
      (if subtract?
        (- addend acc)
        (+ acc addend))
      acc)))

(comment
  (reduce evaluate 2026 data)
  )
