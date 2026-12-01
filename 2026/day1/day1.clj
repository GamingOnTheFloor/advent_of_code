(ns day1.day1 
  (:require
    [clojure.string :as clojure.string]))


(def input (-> "day1/input.1" slurp clojure.string/split-lines))

(def part1-answer (->> input frequencies (sort-by second) reverse (take 3) (map (comp Integer/parseInt first)) (apply *)))

part1-answer

(def part2-answer (->> input frequencies (sort-by second) (take 3) (map (comp Integer/parseInt first)) (apply *)))
part2-answer