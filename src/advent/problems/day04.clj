(ns advent.problems.day04
  (:require [advent.utils.files :refer [read-file-lines]]))

(def wildcard \?)

(defn find-smallest-repeating-period [barcode]
  (->> barcode
       (map-indexed (fn [i _]
                      (let [possible-period-length (inc i)
                            color-position-groups (->> possible-period-length
                                                       range
                                                       (map (fn [idx] [idx #{}]))
                                                       (into {}))
                            grouped-by-position (reduce (fn [groups [idx color]]
                                                          (update groups (mod idx possible-period-length) conj color))
                                                        color-position-groups
                                                        (map-indexed vector barcode))
                            only-required-in-each-position (map (fn [[_ colors]] (disj colors wildcard)) grouped-by-position)]
                        (->> only-required-in-each-position
                             (every? #(< (count %) 2))))))
       (map-indexed (fn [i valid?] [(inc i) valid?]))
       (filter second)
       first
       first))

(defn total-instructions [instructions]
  (->> instructions
       (map find-smallest-repeating-period)
       (reduce +)))

(comment
  ;; Should be: 3
  (find-smallest-repeating-period "rgbrgbrgbr")

  ;; Should be: 5
  (find-smallest-repeating-period "o??v???y")

  ;; Should be: 1
  (find-smallest-repeating-period "??b?????")

  ;; Should be: 16
  (total-instructions ["rgbrgbrgbr"
                       "?rv"
                       "o??v???y"
                       "??bg?v??"
                       "??b?????"
                       "???"]))

;; Problem 1 solution...
(comment
  (-> "input/day04/input.txt"
      read-file-lines
      total-instructions))

(comment
  ;; Should be: 16
  (total-instructions ["rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"]))

;; Problem 2 solution...
(comment
  (->> "input/day04/input.txt"
       read-file-lines
       (apply str)
       find-smallest-repeating-period))
