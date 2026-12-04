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
  (into #{} (map first (filter (fn [[[r c] el]] (= \# el)) forest))))

(defn tree-squares [r c n]
  (for [i (map inc (range n))
        :when (and (>= n (+ r i))
                   (>= n (+ c i)))]
    [[r c] [r (+ c i)] [(+ r i) c] [(+ r i) (+ c i)]]))

(defn forest-squares [candidates-fn forest]
  (let [n (dimensions forest)]
    (reduce into (map (fn [[r c]] (candidates-fn r c n))
                      (forest-trees forest)))))

(defn count-squares [candidates-fn forest]
  (let [trees (forest-trees forest)]
    (count (filter (partial every? trees)
                   (forest-squares candidates-fn forest)))))

(defn solve-1 [forest] (count-squares tree-squares forest))
(u/check solve-1 input 390)

(defn tree-squares-rotated [r c n]
  (for [i (map inc (range n))
        j (range i)
        :let [k (- i j)
              [r1 c1] [(+ r j) (+ c k)]
              [r2 c2] [(+ r1 k) (- c1 j)]
              [r3 c3] [(- r2 j) (- c2 k)]]
        :when (and (every? nat-int? [r c r1 c1 r2 c2 r3 c3])
                   (every? #(<= % n) [r c r1 c1 r2 c2 r3 c3]))]
    [[r c] [r1 c1] [r2 c2] [r3 c3]]))

(defn solve-2 [forest]
  (count-squares tree-squares-rotated forest))

(u/check solve-2 input 2408)
