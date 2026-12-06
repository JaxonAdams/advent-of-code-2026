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
