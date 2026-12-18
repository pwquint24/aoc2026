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

(defn single-square
  "Given the coordinates of a tree, and a potential next corner of the tree to the right, and possibly below, check if
  the remaining two corners are also trees by using the fact that the corners of a square are right angles"
  [[cr cc] [nr nc] trees]
  (let [[vr vc] (mapv - [nr nc] [cr cc])]
    ; we know the square referenced by nr nc contains a tree, now try the one below (rotate
    ; vector 90 clockwise, then the third )
    (if (and (trees (mapv + [nr nc] [vc (- vr)]))
             (trees (mapv + [nr nc] [vc (- vr)] [(- vr) (- vc)])))
      1
      0)))

(defn square-count-rot
  "Number of squares (any orientation) for which [r c] is the 'origin' corner.
  Of the four directed edges going round a square, exactly one has a vector (dr, dc)
  with dr > 0 and dc >= 0, so each square is counted exactly once."
  [trees [r c]]
  (reduce (fn [n [nr nc]]
            (if (and (> nr r) (>= nc c)) ;; only consider trees to the right and below
              (+ n (single-square [r c] [nr nc] trees)) ;; add either zero or one depending on the square existing
              n))
          0
          trees))

(defn full-search [{:keys [size trees]}]
  (transduce (map #(square-count trees size %)) + trees))

(defn full-search-rot [{:keys [trees]}]
  (transduce (map #(square-count-rot trees %)) + trees))

(def test-data (data-process "#.#.#
.....
#.#.#
.....
#.#.#"))

(def test-data2 (data-process ".#...
....#
.....
#....
...#."))

(comment (square-count-rot (:trees test-data) [0 0]))

(comment (single-square [0 1] [1 4] (:trees test-data2)))

(comment (rest (:trees test-data)))

(comment (full-search-rot data))

(comment (full-search data))

(comment (mapv + [1 2] [3 4]))
