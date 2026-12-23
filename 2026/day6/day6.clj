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

(defn grid-to-array-start-line [{:keys [visited current grid]}] {:grid grid, :visited (conj (vec visited) current), :current (first (filter (fn [node] (> 3 (count (set/difference (get grid node) (set (conj (vec visited) current)))))) (set/difference (get grid current) (set (conj (vec visited) current)))))})

(->> (iterate grid-to-array-start-line {:grid grid-made-messy, :visited nil, :current (first origin)})
     (drop 1676)
     first
     :current)

(def grid grid-made-messy)
(first (filter (fn [node] (> 3 (count (set/difference (get grid "424") (set (conj (vec ["392" "1164" "1611" "1592" "1433" "892" "1022"]) "483")))))) (set/difference (get grid "483") (set (conj (vec ["392" "1164" "1611" "1592" "1433" "892" "1022"]) "483")))))

(map #(get grid-made-messy %) (get grid-made-messy "392"))

(defn temp [n] (->> (iterate grid-to-array-start-line {:grid grid-made-messy, :visited nil, :current (first origin)})
                    (drop n)
                    first))

(-> 1676
    temp
    (dissoc :grid)
    :visited
    count)

(count (set/difference (set (-> 1676
                    temp
                    (dissoc :grid)
                    :visited)) (set (get grid "59"))))

