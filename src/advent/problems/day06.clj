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

(defn bfs-shortest-path [graph start goal]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY [start])
         visited #{start}]
    (when-let [path (peek queue)]
      (let [current (peek path)]
        (if (= current goal)
          path
          (let [neighbors (remove visited (get graph current))
                next-paths (map #(conj path %) neighbors)]
            (recur (into (pop queue) next-paths)
                   (into visited neighbors))))))))

(defn manhattan-distance [[x1 y1] [x2 y2]]
  (+ (abs (- x1 x2))
     (abs (- y1 y2))))

(defn manhattan-distance-diamond-points [[center-x center-y] distance]
  (set
   (for [dx (range (- distance) (inc distance))
         :let [dy (- distance (abs dx))]
         y-offset (if (zero? dy) [0] [dy (- dy)])]
     [(+ center-x dx) (+ center-y y-offset)])))

(defn find-coordinates [graph known target-node]
  (let [with-shortest-paths (->> known
                                 (map (fn [node]
                                        (let [shortest-path (bfs-shortest-path graph target-node (key node))]
                                          [(key node) (assoc (val node) :shortest-path-distance (dec (count shortest-path)))])))
                                 (into {}))
        [first-constraint & rest-constraints] with-shortest-paths
        first-coord (-> first-constraint val :coordinates)
        first-distance (-> first-constraint val :shortest-path-distance)
        initial-candidates (manhattan-distance-diamond-points first-coord first-distance)]
    (filter
     (fn [candidate]
       (every? (fn [constraint]
                 (let [coord (-> constraint val :coordinates)
                       distance (-> constraint val :shortest-path-distance)]
                   (= (manhattan-distance candidate coord) distance)))
               rest-constraints))
     initial-candidates)))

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
  (-> sample-instruction-manual
      parse-instructions
      (bfs-shortest-path "3" "2"))

  (-> sample-instruction-manual
      parse-instructions
      (find-coordinates {"1" {:coordinates [11 20]} "2" {:coordinates [10 22]} "3" {:coordinates [12 20]}} "7"))

  (let [graph (->> "input/day06/input.txt"
                   read-file-lines
                   parse-instructions)]
    ; [(count (bfs-shortest-path graph "2026" "1"))
    ;  (count (bfs-shortest-path graph "2026" "2"))
    ;  (count (bfs-shortest-path graph "2026" "3"))]
    (find-coordinates graph {"1" {:coordinates [47 30]} "2" {:coordinates [29 59]} "3" {:coordinates [56 35]}} "2026")))
