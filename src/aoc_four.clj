(ns aoc-four
  (:require [clojure.string :as str]))

;; this is going to compare patt against the initial part of str
;; with the same length as pattern
;; either returning a new or the same pattern if it matches
;; or nil if it doesn't
(defn compare-one [patt bcode]
  (loop [new-pattern []
         cur-ch (first patt)
         rest-pattern (rest patt)
         cur-string (first bcode)
         rest-str (rest bcode)]
    (cond (or (nil? cur-ch) (nil? cur-string))
          new-pattern ;; we've matched the entire string
          (and (not= cur-ch \?) (not= cur-string \?) (not= cur-ch cur-string))
          nil ;; patterns can't match
          :else
          (recur (conj new-pattern
                       (cond
                         (and (= cur-ch \?) (not= cur-string \?)) cur-string
                         (and (= cur-ch \?) (= cur-string \?)) \?
                         (and (not= cur-ch \?) (= cur-string \?)) cur-ch
                         (and (not= cur-ch \?) (not= cur-string \?) (= cur-ch cur-string)) cur-ch))
                 (first rest-pattern)
                 (rest rest-pattern)
                 (first rest-str)
                 (rest rest-str)))))

;;compare character by character if we have
  ;;a ? in the input and ch in the output set the ? to the ch
  ;;if we have a ? and a ? match, and if we have a ch and a ? match
  ;;)

(defn compare-all [patt bcode]
  (loop [p patt
         s bcode]
    (cond (nil? p) nil
          (empty? s) p
          :else
          (recur (compare-one p s)
                 (drop (count patt) s)))))

(defn test-patterns [barcode]
  (let [divs (drop 1 (range (count barcode)))
        bc (seq barcode)]
    (loop [cdiv (first divs)
           rdiv (rest divs)]
      (cond (nil? cdiv) (count bc)
            (compare-all (take cdiv bc) (drop cdiv bc)) cdiv
            :else
            (recur (first rdiv) (rest rdiv))))))

(comment
  (->> "data/four.txt"
       slurp
       str/split-lines
       ;distinct
       (remove str/blank?)
       ; (take 100)
       (map test-patterns)
       (reduce +)))

(comment
  (->> "data/four.txt"
       slurp
       str/split-lines
       str/join
       test-patterns))

(comment
  (let [test-data (seq "?gbrgbrgb")
        test-pattern (seq "rgb")]
    (test-patterns test-data))

  (test-patterns "??bg?v??")

  (test-patterns "??b?????")

  (test-patterns "?rv")

  (let [test-data (seq "o??v???y")]
    (test-patterns test-data)))
