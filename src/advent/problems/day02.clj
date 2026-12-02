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

(defn next-best-waypoint [position remaining]
  (let [remaining-with-distances (map (fn [candidate] [candidate (distance-between-waypoints position candidate)]) remaining)
        sorted (sort-by second > remaining-with-distances)
        best-pick (-> sorted first first)
        remaining-instructions (->> sorted rest (map first) (apply str))]
    [best-pick remaining-instructions]))

(defn optimize-program [program-str]
  (let [starting-position "r"]
    (loop [new-program starting-position
           remaining-waypoints program-str]
      (let [current-pos (-> new-program (string/split #"") last str)
            instructions (into [] (string/split remaining-waypoints #""))
            [best remaining] (next-best-waypoint current-pos instructions)
            with-next-best (str new-program best)]
        (if (seq remaining)
          (recur with-next-best remaining)
          (subs with-next-best 1))))))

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

(comment
  (next-best-waypoint "r" ["r" "y" "b" "r" "y" "b"])

  ;; Should be: rrbbyy
  (optimize-program "rybryb")

  ;; Should be: 32
  (-> "rybryb" optimize-program run-program)

  ;; Should be: rvvvbg
  (optimize-program "vrvbvg")

  ;; Should be: 33
  (-> "vrvbvg" optimize-program run-program)

  ;; Should be: 55
  (-> "groovyyoyo" optimize-program run-program)

  ;; Should be: 103
  (-> "roygbvroygbvroygbv" optimize-program run-program))

;; Problem 2 solution...
(comment
  (-> "input/day02/input.txt"
      read-file-lines
      first
      optimize-program
      run-program))
