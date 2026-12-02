(ns advent.problems.day02
  (:require
   [clojure.string :as string]))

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
