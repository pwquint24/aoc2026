(ns aoc-one.core
  (:require [clojure.string :as str]))

(def datapath "data/one.txt")

(def data (mapv parse-long (str/split-lines (slurp datapath))))

(defn product-of-top-three [numbers]
  (->> numbers
       frequencies
       (sort-by val >)
       (take 3)
       (map key)
       (apply *)))

(defn product-of-last-three [numbers]
  (->> numbers
       frequencies
       (sort-by val)
       (take 3)
       (map key)
       (apply *)))

(println (product-of-top-three data))

(println (product-of-last-three data))
