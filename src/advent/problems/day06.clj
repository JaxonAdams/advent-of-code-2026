(ns advent.problems.day06
  (:require [clojure.string :as string]))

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

(def sample-instruction-manual ["7-8"
                                "6-9,8"
                                "1-4,6"
                                "5-7,6,2"
                                "9-2,4"
                                "3-1"
                                "8-3"])

(comment
  (parse-instructions sample-instruction-manual))
