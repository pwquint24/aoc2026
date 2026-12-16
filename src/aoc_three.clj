(ns aoc-three
  (:require [clojure.string :as str]))

;; The grid is represented as a set of [row col] positions that contain a tree.
;; We count axis-aligned squares whose four corners are all trees.

(defn data-process
  "Returns {:size n :trees #{[row col] ...}} for a square grid of # and . characters."
  [in]
  (let [rows (str/split-lines in)]
    {:size  (count rows)
     :trees (set (for [[r row] (map-indexed vector rows)
                       [c ch]  (map-indexed vector row)
                       :when (= ch \#)]
                   [r c]))}))

(def data (->> "data/three.txt"
               slurp
               data-process))

(defn square-count
  "Number of all-tree squares that have the tree at [r c] as their top-left corner."
  [trees size [r c]]
  (count (for [k (range 1 (- size (max r c)))
               :when (and (trees [r (+ c k)])
                          (trees [(+ r k) c])
                          (trees [(+ r k) (+ c k)]))]
           k)))

(defn full-search [{:keys [size trees]}]
  (transduce (map #(square-count trees size %)) + trees))

(def test-data (data-process "#.#.#
.....
#.#.#
.....
#.#.#"))

(comment (full-search test-data))

(comment (full-search data))
