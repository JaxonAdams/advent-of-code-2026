(ns advent.problems.day03
  (:require [advent.utils.files :refer [read-file-lines]]))

(def tree \#)

(def basic-example ["#...#"
                    "....."
                    "....."
                    "....."
                    "#...#"])

(def basic2 ["#.###"
             ".##.#"
             "##.##"
             ".#.#."
             ".##.#"])

(def complex-example ["#...#"
                      "....."
                      "..#.#"
                      "....."
                      "#.#.#"])

(def big-example ["#####"
                  "#####"
                  "#####"
                  "#####"
                  "#####"])

(def bigger-example ["#######"
                     "#######"
                     "#######"
                     "#######"
                     "#######"
                     "#######"
                     "#######"])

(defn get-tree-positions [field]
  (->> field
       (map-indexed (fn [y row]
                      (map-indexed (fn [x col]
                                     [y x col])
                                   row)))
       (map #(filter (fn [[_ _ val]]
                       (= val tree))
                     %))
       (filter seq)
       (apply concat)
       (map (fn [[y x _]] [y x]))
       (into #{})))

(defn get-tree-squares [t trees]
  (let [trees-in-row (filter #(and (-> % first (= (first t))) (-> % second (> (second t)))) trees)]
    (->> trees-in-row
         (map (fn [tree-in-row]
                (let [dist-to-tree (- (second tree-in-row) (second t))]
                  (if (and
                       (contains? trees [(+ dist-to-tree (first t)) (second t)])
                       (contains? trees [(+ dist-to-tree (first t)) (+ dist-to-tree (second t))]))
                    1
                    0))))
         (reduce +))))

(defn get-rotated-tree-squares [t trees]
  (let [possibles (filter #(and (-> % first (< (first t))) (-> % second (> (second t)))) trees)]
    (->> possibles
         (map (fn [x]
                (let [bottom-left [(+ (first t) (- (second x) (second t)))
                                   (- (second t) (- (first x) (first t)))]
                      bottom-right [(- (first x) (- (second t) (second x)))
                                    (+ (second x) (- (first t) (first x)))]]
                  (if (and
                       (contains? trees bottom-left)
                       (contains? trees bottom-right))
                    1
                    0))))
         (reduce +))))

(defn get-num-squares [forest]
  (let [trees (get-tree-positions forest)]
    (->> trees
         (map #(get-tree-squares % trees))
         (reduce +))))

(defn get-num-squares-with-rotation [forest]
  (let [regular-count-total (get-num-squares forest)
        trees (get-tree-positions forest)]
    (->> trees
         (map #(get-rotated-tree-squares % trees))
         (reduce +)
         (+ regular-count-total))))

(comment
  ;; Should be: 1
  (get-num-squares basic-example)
  ;; Should be: 1
  (get-num-squares basic2)
  ;; Should be: 2
  (get-num-squares complex-example)
  ;; Should be: 30
  (get-num-squares big-example))

;; Problem 1 solution...
(comment
  (-> "input/day03/input.txt"
      read-file-lines
      get-num-squares))

(comment
  ;; Should be: 1
  (get-num-squares-with-rotation basic-example)

  ;; Should be: 196
  (get-num-squares-with-rotation bigger-example))

;; Problem 2 solution...
(comment
  (-> "input/day03/input.txt"
      read-file-lines
      get-num-squares-with-rotation))
