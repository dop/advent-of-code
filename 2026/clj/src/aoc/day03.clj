(ns aoc.day03
  (:require [aoc.utils :as u]
            [clojure.string :as str]))

(defn parse-data [raw]
  (into {}
        (for [[r line] (map-indexed vector (str/split-lines raw))
              [c el]   (map-indexed vector line)]
          [[r c] el])))

(def input (parse-data (u/get-input 3)))

(defn dimensions [forest]
  (reduce max (map first (keys forest))))

(defn forest-trees [forest]
  (into {} (filter (fn [[[r c] el]] (= \# el)) forest)))

(defn tree-squares [r c n]
  (for [i (range (- n (max r c)))]
    [[r c] [r (+ c j 1)] [(+ r j 1) c] [(+ r j 1) (+ c j 1)]]))

(defn forest-squares [candidates-fn forest]
  (let [n (dimensions forest)]
    (reduce into (map (fn [[[r c] _]] (candidates-fn r c n))
                      (forest-trees forest)))))

(defn count-squares [candidates-fn forest]
  (let [trees (forest-trees forest)]
    (count (filter (partial every? trees)
                   (forest-squares candidates-fn forest)))))

(def solve-1 (partial count-squares tree-squares))
(u/check solve-1 input 390)

(defn tree-squares [r c n]
  (for [i (range (- n (max r c)))]
    [[r c] [r (+ c j 1)] [(+ r j 1) c] [(+ r j 1) (+ c j 1)]]))

(def solve-2 (partial count-squares tree-squares-rotated))
(u/check solve-1 input 390)
