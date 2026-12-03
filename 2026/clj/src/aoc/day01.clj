(ns aoc.day01
  (:require [aoc.utils :as u]
            [clojure.string :as str]))

(defn parse-data [data]
  (mapv u/parse-int (u/words data)))

(def input (parse-data (u/get-input 1)))

(defn solve [cmp ids]
  (->> (frequencies ids)
       (sort-by second cmp)
       (take 3)
       (map first)
       (reduce *)))

(defn solve-1 [ids] (solve > ids))

(u/check solve-1 input 165807936)

(defn solve-2 [ids] (solve < ids))

(u/check solve-2 input 302342992)
