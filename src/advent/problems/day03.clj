(ns advent.problems.day03)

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

(defn get-num-squares [forest]
  (let [trees (get-tree-positions forest)]
    (->> trees
         (map #(get-tree-squares % trees))
         (reduce +))))

(comment
  ;; Should be: 1
  (get-num-squares basic-example)
  ;; Should be: 1
  (get-num-squares basic2)
  ;; Should be: 2
  (get-num-squares complex-example)
  ;; Should be: 30
  (get-num-squares big-example))
