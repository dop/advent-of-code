(ns aoc.day04
  (:require [aoc.utils :as u]
            [clojure.string :as str]))

(def input (str/split-lines (u/get-input 4)))

(def example
  (str/split-lines "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"))

(defn match-char? [pat x]
  (cond (= pat x) pat
        (= pat \?) x
        (= x \?) pat))

(defn match-once? [pat s]
  (let [npat (map match-char? pat s)]
    (when (every? identity npat)
      (apply str npat))))

(defn chop [n s]
  (loop [parts [] rest s]
    (if (empty? rest)
      parts
      (let [m (min n (count rest))]
        (recur (conj parts (subs rest 0 m))
               (subs rest m))))))

(defn match-all? [pat s]
  (let [n (count pat)
        parts (chop n s)]
    (reduce (fn [pat part]
              (when pat
                (match-once? pat part)))
            pat parts)))

(defn find-match [s]
  (let [n (count s)]
   (loop [i 1]
     (let [pat (subs s 0 i)]
       (if (match-all? pat s)
         pat
         (recur (inc i)))))))

(defn solve-1 [input]
  (reduce + (map (comp count find-match) input)))

(u/check solve-1 example 16)
(u/check solve-1 input 8078)

(def example-2 (str/split-lines "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r"))

(defn solve-2 [input]
  (count (find-match (apply str input))))

(u/check solve-2 example-2 16)
(u/check solve-2 input 1857)
