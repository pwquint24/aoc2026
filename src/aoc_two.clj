(ns aoc.two
  (:require [clojure.string :as str]))

(def datapath "data/two.txt")

(def waypoints "roygbv")

(def colors
  (->  waypoints
       seq
       (zipmap (range))))

(defn convert-instructions [ins]
  (->> ins
       seq
       (map colors)
       (filter number?)))

(def instructions (->> datapath
                       slurp
                       convert-instructions))

(defn get-distance "Get the total distance travelled for a given set of instructions" [instructions]
  (let [withstart (conj instructions 0)
        distances (map - instructions withstart)
        adjusted (map #(if (<= % 0) (+ 6 %) %) distances)]
    (apply + adjusted)))

(comment (get-distance (convert-instructions "vbgyor")))

(println-str "Total Distance:" (get-distance instructions))

;; The rearrangement to get maximum distance is simply converting r to 6 and then sorting
(println-str "Total Maximised Distance:" (->> instructions
                                              (map #(if (= % 0) 6 %))
                                              sort
                                              reverse
                                              get-distance))
