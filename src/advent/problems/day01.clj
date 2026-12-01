(ns advent.problems.day01
  (:require [advent.utils.files :refer [read-file-lines]]))

(def sample-input ["57" "57" "55" "57" "76" "78" "57" "45" "43" "78" "43" "76" "43" "78" "57" "45" "57" "76" "43" "43" "76"])

(defn get-id-frequencies [ids]
  (->> ids
       (map Integer/parseInt)
       frequencies
       (sort-by second)))

(defn n-most-common [n ids]
  (->> ids
       get-id-frequencies
       reverse
       (take n)
       (map first)))

(defn n-least-common [n ids]
  (->> ids
       get-id-frequencies
       (take n)
       (map first)))

(defn product-of-n-most-common [ids n]
  (->> ids
       (n-most-common n)
       (reduce *)))

(defn product-of-n-least-common [ids n]
  (->> ids
       (n-least-common n)
       (reduce *)))

;; Should be: 186276
(comment
  (product-of-n-most-common sample-input 3))

;; Should be: 193050
(comment
  (product-of-n-least-common sample-input 3))

;; Problem 1 solution...
(comment
  (-> "input/day01/input.txt"
      read-file-lines
      (product-of-n-most-common 3)))

;; Problem 2 solution...
(comment
  (-> "input/day01/input.txt"
      read-file-lines
      (product-of-n-least-common 3)))
