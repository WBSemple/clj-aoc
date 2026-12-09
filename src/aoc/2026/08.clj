(ns aoc.2026.08
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def data (common/data))

(defn password
  [seed start length]
  (loop [step     1
         extended seed]
    (if (< (count extended) (dec (+ start length)))
      (recur (inc step) (str extended (str/reverse (subs extended (dec step) (dec (* step 2))))))
      (subs extended (dec start) (dec (+ start length))))))

(comment
  (password "abcde" 60 8)
  (let [[seed start length] (mapv (comp last #(str/split % #": ")) data)]
    (password seed (parse-long start) (parse-long length)))
  )
