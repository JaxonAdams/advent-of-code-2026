(ns advent.problems.day01)

(def sample-input [57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76])

(defn n-most-common [n ids]
  (->> ids
       frequencies
       (sort-by second)
       reverse
       (take n)
       (map first)))

(defn product-of-n-most-common [ids n]
  (->> ids
       (n-most-common n)
       (reduce *)))

(comment

  ;; Should be: 186276
  (product-of-n-most-common sample-input 3))
