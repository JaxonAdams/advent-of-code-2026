(ns advent.problems.day02
  (:require
   [clojure.string :as string]
   [advent.utils.files :refer [read-file-lines]]))

(def waypoints (cycle ["r" "o" "y" "g" "b" "v"]))

(defn distance-between-waypoints [current-wp next-wp]
  (let [starting-with-current (drop-while #(not= current-wp %) waypoints)
        until-target (take-while #(not= next-wp %) (rest starting-with-current))]
    (inc (count until-target))))

(defn run-program [program-str]
  (let [starting-position "r"
        instructions (into [starting-position] (string/split program-str #""))
        moves (partition 2 1 instructions)]
    (->> moves
         (map #(apply distance-between-waypoints %))
         (reduce +))))

(comment
  (take 10 waypoints)
  (distance-between-waypoints "o" "b")

  ;; Should be: 16
  (run-program "obbvb")

  ;; Should be: 11
  (run-program "roygbv")

  ;; Should be: 30
  (run-program "vbgyor")

  ;; Should be: 35
  (run-program "vvvvvv"))

;; Problem 1 solution...
(comment
  (-> "input/day02/input.txt"
      read-file-lines
      first
      run-program))
