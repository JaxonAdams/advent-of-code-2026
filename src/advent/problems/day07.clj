(ns advent.problems.day07
  (:require [clojure.string :as string]
            [advent.utils.files :refer [read-file-lines]]))

(def exact-location #"(\w+) is at (\d+),(\d+)")
(def next-to #"(\w+) is ([\+|\-]\d+),([\+|\-]\d+) from (\w+)")
(def between #"(\w+) is between (\w+) and (\w+)")

(defn parse-delta [d-str]
  (let [operator (condp = (first d-str)
                   \+ +
                   \- -)
        operand (Integer/parseInt (apply str (rest d-str)))]
    #(operator % operand)))

(defn find-with-func [instruction-map [func & args]]
  (println func "CALLED WITH:" [args])
  (apply func instruction-map args))

(defn find-with-exact-location [_instruction-map x y]
  [(Integer/parseInt x) (Integer/parseInt y)])

(defn find-with-next-to [instruction-map dx dy reference-id]
  (let [[rx ry] (->> reference-id
                     instruction-map
                     (find-with-func instruction-map))
        shift-x (parse-delta dx)
        shift-y (parse-delta dy)]
    [(shift-x rx) (shift-y ry)]))

(defn find-with-between [instruction-map ref-a ref-b]
  (let [[xa ya] (->> ref-a
                     instruction-map
                     (find-with-func instruction-map))
        [xb yb] (->> ref-b
                     instruction-map
                     (find-with-func instruction-map))]
    [(/ (+ xa xb) 2) (/ (+ ya yb) 2)]))

(defn parse-instruction [instruction]
  (let [instruction-parts (condp re-matches instruction
                            exact-location :>> (fn [captured] (into [find-with-exact-location] (rest captured)))
                            next-to :>> (fn [captured] (into [find-with-next-to] (rest captured)))
                            between :>> (fn [captured] (into [find-with-between] (rest captured))))]
    instruction-parts))

(defn load-instructions [instruction-strs]
  (let [instruction-map (->> instruction-strs
                             (map parse-instruction)
                             (reduce (fn [instructions instruction-parts]
                                       (assoc instructions
                                              (second instruction-parts)
                                              (into [(first instruction-parts)] (->> instruction-parts rest rest))))
                                     {}))]
    instruction-map))

(defn find-by-id [instructions-strs id]
  (let [instructions (load-instructions instructions-strs)]
    (->> id
         instructions
         (find-with-func instructions))))

(def sample-instructions ["A is at 10606,13707"
                          "B is +17,-161 from A"
                          "C is -91,+60 from D"
                          "E is at 10379,13888"
                          "G is +0,-0 from H"
                          "SHOVEL is between F and C"
                          "F is at 9960,13817"
                          "D is between E and B"])

(comment
  (load-instructions sample-instructions)

  (let [instructions (load-instructions sample-instructions)]
    ; (find-with-next-to instructions "+17" "-161" "A")
    (find-with-between instructions "E" "B"))

  (find-by-id sample-instructions "SHOVEL"))

;; Problem 1 solution...
(comment
  (-> "input/day07/input.txt"
      read-file-lines
      (find-by-id "SHOVEL")))
