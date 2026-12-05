(ns advent.problems.day05
  (:require [clojure.string :as string]
            [clojure.math.combinatorics :as combo]
            [clojure.set :as set]
            [advent.utils.files :refer [read-file-lines]]))

(def append-button #"\[(\d+)\]")
(def multiply-button #"\[\*(\d+)\]")
(def divide-button #"\[\/(\d+)\]")
(def replace-button #"\[(\d+)\->(\d+)\]")
(def oct-button #"\[oct\]")
(def backspace-button #"\[bksp\]")

(defn append [current-display captured-value]
  (let [value (first captured-value)]
    (if (= "0" current-display)
      value
      (str current-display value))))

(defn multiply [current-display captured-value]
  (let [product (-> captured-value first Integer/parseInt)
        current (Integer/parseInt current-display)]
    (str (* current product))))

(defn divide [current-display captured-value]
  (let [divisor (-> captured-value first Integer/parseInt)
        current (Integer/parseInt current-display)]
    (str (quot current divisor))))

(defn replace-val [current-display prev-val replace-with]
  (string/replace current-display prev-val replace-with))

(defn octal [current-display]
  (->> current-display
       Integer/parseInt
       (format "%o")))

(defn backspace [current-display]
  (let [with-last-removed (butlast current-display)]
    (if (seq with-last-removed)
      (apply str with-last-removed)
      "0")))

(defn press-button [current-display button]
  (condp re-matches button
    append-button    :>> #(append current-display (rest %))
    multiply-button  :>> #(multiply current-display (rest %))
    divide-button    :>> #(divide current-display (rest %))
    replace-button   :>> #(apply replace-val current-display (rest %))
    oct-button       (octal current-display)
    backspace-button (backspace current-display)))

(defn press-buttons [buttons-to-press]
  (reduce
   #(press-button % %2)
   "0"
   buttons-to-press))

(defn results-of-selections-n-presses [n available-buttons-str]
  (let [available-buttons (string/split available-buttons-str #" ")]
    (->> (range 1 (inc n))
         (map #(combo/selections available-buttons %))
         (map (fn [combos]
                (->> combos
                     (map (fn [button-sequence]
                            (press-buttons button-sequence)))
                     (into #{}))))
         (apply set/union))))

(defn sum-of-possible-outcomes [n available-buttons-str]
  (->> (results-of-selections-n-presses n available-buttons-str)
       (map Integer/parseInt)
       (reduce +)))

(defn all-reachable-displays [max-display-len available-buttons-str]
  (let [available-buttons (string/split available-buttons-str #" ")]
    (loop [queue (conj clojure.lang.PersistentQueue/EMPTY "0")
           visited #{"0"}
           results #{}]
      (if (empty? queue)
        results
        (let [current (peek queue)
              rest-queue (pop queue)
              next-states (->> available-buttons
                               (map #(press-button current %))
                               (filter #(<= (count %) max-display-len))
                               (remove visited))]
          (recur (into rest-queue next-states)
                 (into visited next-states)
                 (into results next-states)))))))

(defn sum-of-possible-outcomes-by-display-length [max-display-len available-buttons-str]
  (->> (all-reachable-displays max-display-len available-buttons-str)
       (map Integer/parseInt)
       (reduce +)))

(comment
  (re-matches append-button "[9]")
  (re-matches multiply-button "[*9]")
  (re-matches divide-button "[/2]")
  (re-matches replace-button "[1->9]")
  (re-matches oct-button "[oct]")
  (re-matches backspace-button "[bksp]"))

(comment
  (-> "0"
      (press-button "[3]")
      (press-button "[3]"))

  (press-button "123" "[*11]")

  (-> "118"
      (press-button "[/7]")
      (press-button "[/7]"))

  (press-button "101" "[1->8]")
  (press-button "0" "[0->8]")

  (-> "123"
      (press-button "[oct]")
      (press-button "[oct]"))

  (press-button "26" "[bksp]")
  (press-button "2" "[bksp]")
  (press-button "0" "[bksp]"))

(comment
  ;; Should be: 4268
  (sum-of-possible-outcomes 3 "[9] [*9] [/2] [1->9] [oct] [bksp]"))

;; Problem 1 solution...
(comment
  (->> "input/day05/input.txt"
       read-file-lines
       first
       (sum-of-possible-outcomes 3)))

(comment
  ;; Should be: 35332647
  (sum-of-possible-outcomes-by-display-length 4 "[9] [*9] [/2] [1->9] [oct] [bksp]"))

;; Problem 2 solution...
(comment
  (->> "input/day05/input.txt"
       read-file-lines
       first
       (sum-of-possible-outcomes-by-display-length 4)))
