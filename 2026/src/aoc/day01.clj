(ns aoc.day01
  (:require [clojure.string :as str]))

(defn parse [path]
  (->> (slurp path)
       str/split-lines
       (keep parse-long)))

(defn ranked [ids]
  (->> (frequencies ids)
       (sort-by second)))

(defn product-of [n pairs]
  (transduce (comp (map key) (take n)) * 1 pairs))

(defn solve [ids]
  (let [r (ranked ids)]
    [(product-of 3 (reverse r))
     (product-of 3 r)]))

(defn -main [& _]
  (let [[p1 p2] (solve (parse "inputs/day01"))]
    (println (format "Day 1%nPart 1: %d%nPart 2: %d" p1 p2))))

