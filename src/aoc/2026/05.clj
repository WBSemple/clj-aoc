(ns aoc.2026.05
  (:require [aoc.common :as common]
            [clojure.math.combinatorics :as combo]
            [clojure.string :as str]))

(def data (common/data))

(defn calc
  [display instruction]
  (condp re-matches instruction
    #"\d" (+ (* display 10) (Integer/parseInt instruction))
    #"\*\d" (* display (Integer/parseInt (subs instruction 1)))
    #"/\d" (quot display (Integer/parseInt (subs instruction 1)))
    #"\d->\d" (Integer/parseInt (str/replace (str display) (first instruction) (last instruction)))
    #"oct" (Integer/parseInt (format "%o" display))
    #"bksp" (quot display 10)))

(defn evaluate
  [instructions]
  (reduce calc 0 instructions))

(defn all-numbers
  [input]
  (let [instructions (rest (str/split input #"[\[\] ]+"))]
    (-> #{0}
        (into (map #(evaluate [%])) instructions)
        (into (map evaluate (combo/selections instructions 2)))
        (into (map evaluate (combo/selections instructions 3))))))

(comment
  (calc 10 "9")
  (calc 10 "*9")
  (calc 90 "/9")
  (calc 90 "9->8")
  (calc 123 "oct")
  (calc 129 "bksp")

  (apply + (all-numbers "[9] [*9] [/2] [1->9] [oct] [bksp]"))
  (apply + (all-numbers (first data)))
  )
