(ns day3.day3
  (:require
   [clojure.string :as str]))


(def input (-> "day3/input.1" slurp str/split-lines))

(def example-1 (str/split-lines "#.#.#\n.....\n#.#.#\n.....\n#.#.#"))
(def example-1-answer 5)

(defn max-size [forest] [(count (nth forest 0)) (count forest)])

(defn tree? [forest [x y]] (= (nth (nth forest y) x) \#))

(defn square? [forest vecs] (every? true? (map (fn [vec] (tree? forest vec)) vecs)))

(defn get-corners [[top-left-x top-left-y] [bottom-right-x bottom-right-y]] [[top-left-x top-left-y], [top-left-x bottom-right-y], [bottom-right-x top-left-y], [bottom-right-x, bottom-right-y]])

(defn possible-squares [forest [x y]] (let [[max-x max-y] (max-size forest)] (dissoc (zipmap (range x max-x) (range y max-y)) x)))

(defn squares [location
               forest]
  (->> location (possible-squares forest) (map #(get-corners location %)) (map #(square? forest %)) (filter true?) count))


(def part1-answer (apply + (let [forest input]
  (map #(squares % forest) (apply concat (map-indexed (fn [y row] 
                (map (fn [[x _]] [x y]) (filter (fn [[_ char]] (= char \#)) 
                        (map-indexed vector row))))
             forest))))))
part1-answer

