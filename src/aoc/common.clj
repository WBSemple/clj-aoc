(ns aoc.common
  (:require [clojure.java.io :as io]
            [clojure.string :as string]))

(defmacro data []
  (let [[_ year# day#] (string/split (str *ns*) #"\.")]
    `(line-seq (io/reader (io/resource ~(str year# \/ day#))))))
