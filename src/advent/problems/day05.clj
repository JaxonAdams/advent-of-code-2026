(ns advent.problems.day05
  (:require [clojure.string :as string]))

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
