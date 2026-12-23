(ns day6.day6
  (:require
   [clojure.math :as math]
   [clojure.string :as str]
   [clojure.set :as set]))


(def input (-> "day6/input.1" slurp str/split-lines))

(def example {"7" #{"8"}, "6" #{"8" "9"}, "1" #{"4" "6"}, "5" #{"7" "6" "2"}, "9" #{"2" "4"}, "3" #{"1"} "8" #{"3"}})

(def mapped (into {} (map (fn [line]
                            (let [k (first (str/split line #"\-"))
                                  v (set (str/split (apply str (second (str/split line #"\-"))) #","))] {k v})) input)))

(math/sqrt (count (set (concat (keys mapped) (apply concat (vals mapped)))))) ;; 41 by 41 square, every node has some connections. Find 21,21

(def grid-made-messy (reduce (fn [grid [origin nodes]] (reduce (fn [grid node] (into grid (assoc grid node (conj (set (get grid node)) origin)))) grid nodes)) mapped mapped))

(def four-corners (filter (fn [[_ nodes]] (= 2 (count nodes))) grid-made-messy))

(def origin (first four-corners)) ;; 0,0 Bottom left

(def grid grid-made-messy)


;; given a grid, find the edges, return with edges removed
(defn remove-edges [grid] (let [edges (filter (fn [[_ links]] (<= (count links) 3)) grid)
                                new-grid (apply (partial dissoc grid) (keys edges))]
                            (into new-grid (map (fn [[node links]] {node (set/difference links (set (keys edges)))}) new-grid))))

(def part1-answer (->> (iterate remove-edges grid)
     (drop 20)
     first
     keys
     first))

part1-answer

(->> (iterate remove-edges grid)
     (take 21)
     (map (fn [grid] (filter (fn [[_ links]] (<= (count links) 3)) grid)))
     (map (fn [grid] (filter (fn [[node _]] (some true? (map (fn [find-node] (= node find-node)) ["1" "2" "3" "2026"]))) grid)))
     )