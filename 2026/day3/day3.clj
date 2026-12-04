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

(defn tree-locations [forest] (apply concat (map-indexed (fn [y row]
                                                (map (fn [[x _]] [x y]) (filter (fn [[_ char]] (= char \#))
                                                                                (map-indexed vector row))))
                                              forest)))

(def part1-answer (apply + (let [forest input]
                             (map #(squares % forest) (tree-locations forest)))))
part1-answer

;; #.###
;; .##.#
;; ##.##
;; .#.#.
;; .##.#

(def example-2 (str/split-lines "#.###\n.##.#\n##.##\n.#.#.\n.##.#\n"))
(def example-2-answer 5)

(def example-3 (str/split-lines "#######\n#######\n#######\n#######\n#######\n#######\n#######\n"))
(def example-3-answer 196)

(defn possible-second-points [forest [x y]] 
  (for [i (range (inc x) (first (max-size forest)))
        j (range y (second (max-size forest)))]
    [i j]))

(defn get-rotated-corners [[x y] [x2 y2]]
  (let [point1 [x y]
        point2 [x2 y2]
        point3 [(+ (- (- y y2)) x2) (+ (- x x2) y2)] ;; point1 rotated ccw 90 around point2
        point4 [(+ (- (- y y2)) x) (+ (- x x2) y)] ;; point2 rotated cw 90 around point1
        ] (set [point1 point2 point3 point4])))

(defn valid-points? [forest points] (let [[max-x max-y] (max-size forest)] (every? true? (map (fn [[x y]] (and (< -1 x max-x) (< -1 y max-y))) points))))

(defn part2-answer [] 
  (let [forest input]
  (->> forest
       tree-locations
       (map (fn [tree] [tree (possible-second-points forest tree)]))
       (map (fn [[point1 point2]] (map (partial get-rotated-corners point1) point2)))
       (apply concat)
       (filter (fn [points] (and (valid-points? forest points) (square? forest points))))
       set
       count)))
part2-answer

;; "Elapsed time: 4526.718839 msecs" Not my proudest brute force
(time (part2-answer))
