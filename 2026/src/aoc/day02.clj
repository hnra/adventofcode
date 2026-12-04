(ns aoc.day02
  (:require [clojure.string :as str]))

(defn parse [path] (str/trim (slurp path)))

(defn distance [from to]
  (let [waypoints "roygbv"]
    (let [f (str/index-of waypoints from)]
      (let [t (str/index-of waypoints to)]
        (+ 1 (mod (- t (+ 1 f)) 6))))))

(defn solve [xs]
  (second (reduce
           (fn [[from d] to]
             [to (+ d (distance from to))])
           ["r" 0]
           xs)))

(defn -main [& _]
  (let [p1 (solve (parse "inputs/day02"))]
    (println (format "Day 2%nPart 1:%d" p1))))
