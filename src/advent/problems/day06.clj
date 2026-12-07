(ns advent.problems.day06
  (:require [clojure.string :as string]
            [advent.utils.files :refer [read-file-lines]]))

(defn add-edge [graph node neighbor]
  (-> graph
      (update node (fnil conj #{}) neighbor)
      (update neighbor (fnil conj #{}) node)))

(defn add-edges [graph node neighbors]
  (reduce
   #(add-edge % node %2)
   graph
   neighbors))

(defn parse-instructions [manual]
  (->> manual
       (map #(string/split % #"-"))
       (map (fn [[light connections]]
              [light
               (into [] (string/split connections #","))]))
       (reduce
        #(apply add-edges % %2)
        {})))

(defn bfs-max-distance-from-node [graph start]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY [start 0])
         visited #{start}
         max-distance 0]
    (if (empty? queue)
      max-distance
      (let [[current distance] (peek queue)
            neighbors (remove visited (get graph current))
            next-queue (into (pop queue) (map #(vector % (inc distance)) neighbors))
            next-visited (into visited neighbors)]
        (recur next-queue next-visited (max max-distance distance))))))

(defn find-center [graph]
  (->> graph
       keys
       (map (fn [node] [node (bfs-max-distance-from-node graph node)]))
       (into {})
       (sort-by val)
       first
       key))

(defn step-delta [[x1 y1] [x2 y2]]
  [(- x2 x1) (- y2 y1)])

(defn add-vec [[x1 y1] [x2 y2]]
  [(+ x1 x2) (+ y1 y2)])

(defn manhattan-distance [[x1 y1] [x2 y2]]
  (+ (abs (- x1 x2))
     (abs (- y1 y2))))

(def unit-dirs
  [[1 0] [-1 0] [0 1] [0 -1]])

(defn valid-placement? [placed coord->node graph node pos]
  (and (not (contains? coord->node pos))
       (let [neighbors (get graph node)]
         (and
          (every? (fn [nbr]
                    (if-let [nbr-pos (placed nbr)]
                      (= 1 (manhattan-distance pos nbr-pos))
                      true))
                  neighbors)
          (every? (fn [dir]
                    (if-let [adj-node (coord->node (add-vec pos dir))]
                      (contains? neighbors adj-node)
                      true))
                  unit-dirs)))))

(defn candidate-positions [placed coord->node graph node]
  (let [placed-nbrs (filter placed (get graph node))]
    (->> placed-nbrs
         (mapcat (fn [nbr]
                   (let [nbr-pos (placed nbr)]
                     (map #(add-vec nbr-pos %) unit-dirs))))
         distinct
         (filter #(valid-placement? placed coord->node graph node %)))))

(defn most-constrained-node [placed graph frontier]
  (apply max-key
         (fn [node]
           (count (filter placed (get graph node))))
         frontier))

(defn build-relative-grid [graph]
  (let [corner (key (first (filter #(= 2 (count (val %))) graph)))
        [n1 n2] (vec (get graph corner))
        initial-placed {corner [0 0]
                        n1 [1 0]
                        n2 [0 1]}
        initial-coord->node {[0 0] corner
                             [1 0] n1
                             [0 1] n2}
        initial-frontier (-> #{}
                             (into (get graph corner))
                             (into (get graph n1))
                             (into (get graph n2))
                             (disj corner n1 n2))]
    (loop [stack (list [initial-placed initial-coord->node initial-frontier])]
      (when-let [[placed coord->node frontier] (first stack)]
        (if (= (count placed) (count graph))
          placed
          (let [node (most-constrained-node placed graph frontier)
                cands (candidate-positions placed coord->node graph node)
                next-states (map (fn [pos]
                                   (let [next-placed (assoc placed node pos)
                                         next-c2n (assoc coord->node pos node)
                                         next-frontier (-> (disj frontier node)
                                                           (into (remove next-placed (get graph node))))]
                                     [next-placed next-c2n next-frontier]))
                                 cands)]
            (recur (into (rest stack) next-states))))))))

(defn transforms []
  (let [rotations [#(let [[x y] %] [x y])
                   #(let [[x y] %] [(- y) x])
                   #(let [[x y] %] [(- x) (- y)])
                   #(let [[x y] %] [y (- x)])]
        flips [#(let [[x y] %] [x y])
               #(let [[x y] %] [(- x) y])]]
    (for [flip flips
          rot rotations]
      (comp rot flip))))

(defn orient-grid [relative-grid anchors]
  (let [[anchor-id anchor-target] (first anchors)]
    (->> (transforms)
         (some (fn [t]
                 (let [transformed (into {} (map (fn [[k v]] [k (t v)])) relative-grid)
                       offset (step-delta (transformed anchor-id) anchor-target)
                       shifted (into {} (map (fn [[k v]] [k (add-vec v offset)])) transformed)]
                   (when (every? (fn [[id target]] (= (shifted id) target)) anchors)
                     shifted)))))))

(defn find-node-coordinates [manual node-id anchors]
  (let [graph (parse-instructions manual)
        relative-grid (build-relative-grid graph)
        oriented (orient-grid relative-grid anchors)]
    (get oriented node-id)))

(def sample-instruction-manual ["7-8"
                                "6-9,8"
                                "1-4,6"
                                "5-7,6,2"
                                "9-2,4"
                                "3-1"
                                "8-3"])

(comment
  (parse-instructions sample-instruction-manual)

  (-> sample-instruction-manual
      parse-instructions
      (bfs-max-distance-from-node "6"))

  ;; Should be: "6"
  (-> sample-instruction-manual
      parse-instructions
      find-center))

;; Problem 1 solution...
(comment
  (->> "input/day06/input.txt"
       read-file-lines
       parse-instructions
       find-center))

(comment
  ;; Should be: [12 22]
  (find-node-coordinates sample-instruction-manual "7" {"1" [11 20]
                                                        "2" [10 22]
                                                        "3" [12 20]}))

;; Part 2 solution...
(comment
  (-> "input/day06/input.txt"
      read-file-lines
      (find-node-coordinates "2026" {"1" [47 30]
                                     "2" [29 59]
                                     "3" [56 35]})))
