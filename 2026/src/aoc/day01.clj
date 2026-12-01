(ns aoc.day01
  (:require [clojure.string :as str]))

(defn parse [path]
  (->> (slurp path)
       str/split-lines
       (map parse-long)))

(defn sorted-ids [ids]
  (->> (frequencies ids)
       (sort-by second)))

(defn prod-3 [ids]
  (->> (take 3 ids)
       (map first)
       (reduce *)))

(defn part1 [ids]
  (->> (sorted-ids ids)
       reverse
       prod-3))

(defn part2 [ids]
  (->> (sorted-ids ids)
       prod-3))

(defn -main [& _]
  (let [ids (parse "inputs/day01")]
    (println "Day 1\nPart 1: " (part1 ids) "\nPart 2: " (part2 ids))))
