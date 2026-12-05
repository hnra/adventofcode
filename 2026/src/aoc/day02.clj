(ns aoc.day02
  (:require [clojure.string :as str]))

(defn parse [path] (str/trim (slurp path)))

(def waypoints "roygbv")

(def ix (zipmap waypoints (range)))

(defn distance [from to]
  (inc (mod (- (ix to) (ix from) 1) 6)))

(defn path-cost [xs]
  (->> (cons \r xs)
       (partition 2 1)
       (transduce (map (fn [[from to]] (distance from to))) + 0)))

(defn maximize-path-cost [xs]
  (sort-by #(mod (- (ix %)) 6) xs))

(defn -main [& _]
  (let [path (parse "inputs/day02")
        p1 (path-cost path)
        p2 (path-cost (maximize-path-cost path))]
    (println (format "Day 2%nPart 1:%d%nPart 2: %d" p1 p2))))
