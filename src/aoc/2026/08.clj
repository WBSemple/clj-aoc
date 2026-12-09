(ns aoc.2026.08
  (:require [aoc.common :as common]
            [clojure.string :as str]))

(def data (common/data))

(def input
  (let [[seed start length] (mapv (comp last #(str/split % #": ")) data)]
    {:seed seed :start (parse-long start) :length (parse-long length)}))

(defn password
  [seed start length]
  (loop [step     1
         extended seed]
    (if (< (count extended) (dec (+ start length)))
      (recur (inc step) (str extended (str/reverse (subs extended (dec step) (dec (* step 2))))))
      (subs extended (dec start) (dec (+ start length))))))

(comment
  (password "abcde" 60 8)
  (password (:seed input) (:start input) (:length input))
  )

(defn triangular-root
  [x]
  (-> (Math/sqrt (inc (* 8 x)))
      (dec)
      (/ 2)))

(defn triangular-number [x]
  (-> (* x (inc x))
      (quot 2)))

(defn seed-index
  [seed-length index]
  (if (<= index seed-length)
    index
    (let [step     (long (Math/ceil (triangular-root (- index seed-length))))
          step-end (+ (triangular-number step) seed-length)]
      (->> (+ step (- step-end index))
           (seed-index seed-length)))))

(defn password-fast
  [seed start length]
  (let [seed-length (count seed)]
    (transduce (map #(nth seed (dec (seed-index seed-length %))))
               str
               (range start (+ start length)))))

(comment
  (password-fast "abcde" 60 8)
  (password-fast (:seed input) (:start input) (:length input))
  (password-fast "abcde" 100000000000060 8)
  (password-fast (:seed input) (+ (:start input) 100000000000000) (:length input))
  )
