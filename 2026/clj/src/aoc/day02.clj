(ns aoc.day02
  (:require [aoc.utils :as u]
            [clojure.string :as str]))

(def waypoints "roygbv")

(def input (str/trim (u/get-input 2)))

(defn waypoints-distance [a b]
  (let [ia (str/index-of waypoints a)
        ib (str/index-of waypoints b)]
    (cond (< ia ib) (- ib ia)
          (> ia ib) (- (count waypoints) (- ia ib))
          :else     (count waypoints))))

(def distance-map
  (into {} (for [a waypoints b waypoints]
             [(str a b) (waypoints-distance a b)])))

(defn solve-1 [instructions]
  (loop [distance 0
         current \r
         rest instructions]
    (if (empty? rest)
      distance
      (let [next (first rest)]
        (recur (+ distance (distance-map (str current next)))
               next
               (subs rest 1))))))

(u/check solve-1 input 3895)

(defn best-distance [current candidates]
  (first
   (sort (fn [a b] (> (second a) (second b)))
         (for [[candidate _] candidates]
           [candidate (distance-map (str current candidate))]))))

(defn solve-2 [instructions]
  (loop [distance 0
         current \r
         candidates (frequencies instructions)]
    (prn [current distance])
    (cond
      (empty? candidates) distance

      :else (let [[next dist] (best-distance current candidates)]
              (recur (+ distance dist (* 6 (- (candidates next) 1)))
                     next
                     (dissoc candidates next))))))

(u/check solve-2 "rybryb" 32)
(u/check solve-2 "vrvbvg" 33)
(u/check solve-2 "groovyyoyo" 55)
(u/check solve-2 "roygbvroygbvroygbv" 103)
(u/check solve-2 input 6337)
