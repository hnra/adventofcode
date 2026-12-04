(ns aoc.day02
  (:require [clojure.string :as str]))

(defn parse [path] (str/trim (slurp path)))

(def waypoints "roygbv")

(def ix (zipmap waypoints (range)))

(defn distance [from to]
  (inc (mod (- (ix to) (ix from) 1) 6)))

(defn solve [xs]
  (->> (cons \r xs)
       (partition 2 1)
       (transduce (map (fn [[from to]] (distance from to))) + 0)))

(defn -main [& _]
  (let [p1 (solve (parse "inputs/day02"))]
    (println (format "Day 2%nPart 1:%d" p1))))
