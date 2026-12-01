(ns aoc.common
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [java.time LocalDate]))

(def package (File/.getParentFile (io/file *file*)))

(defn txt-path
  [year day]
  (format "%s/%d/%02d.txt" package year day))

(defn clj-path
  [year day]
  (format "%s/%d/%02d.clj" package year day))

(defmacro data []
  (let [[year# day#] (->> (str/split (str *ns*) #"\.")
                          (rest)
                          (mapv ^[String] Integer/parseInt))]
    `(line-seq (io/reader ~(txt-path year# day#)))))

(defn new-day!
  [year day]
  (-> (txt-path year day)
      (doto io/make-parents)
      (spit ""))
  (-> (clj-path year day)
      (doto io/make-parents)
      (spit (str/join "\n"
                      [(format "(ns aoc.%d.%02d" year day)
                       "  (:require [aoc.common :as common]))"
                       ""
                       "(def data (common/data))"
                       ""]))))

(defn today! []
  (let [today (LocalDate/now)]
    (new-day! (LocalDate/.getYear today)
              (LocalDate/.getDayOfMonth today))))

(comment
  (today!)
  )
