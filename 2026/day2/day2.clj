(ns day2.day2 
  (:require
    [clojure.string :as str]))


(def input (-> "day2/input.1" slurp str/split-lines first))

;; (def distance-array [
;;     ;r o y g b v
;;     [6 5 4 3 2 1];r
;;     [1 6 5 4 3 2];o
;;     [2 1 6 5 4 3];y
;;     [3 2 1 6 5 4];g
;;     [4 3 2 1 6 5];b
;;     [5 4 3 2 1 6];v
;; ])


;; r = 0
;; o = 1
;; y = 2
;; g = 3
;; b = 4
;; v = 5

;; 1 to 5 travel 4
;; 5 to 3 travel -2 modulo 6 = 4

(defn distance [x] 
    (let [modulo (mod x 6)]
        (if (= modulo 0)
        6
        modulo)))

(def part1-answer (->> (str/escape input {\r 0, \o 1, \y 2, \g 3, \b 4, \v 5}) (map (comp (fn [x] (- x 48)) int)) (reduce (fn [total x] (+ total (distance (- x total)))) 0)))
part1-answer

;; r = 5
;; o = 0
;; y = 1
;; g = 2
;; b = 3
;; v = 4

(def part2-input (str/escape (->> (str/escape input {\r 5, \o 0, \y 1, \g 2, \b 3, \v 4}) (map (comp (fn [x] (- x 48)) int)) sort reverse (apply str)) {\5 \r, \0 \o, \1 \y, \2 \g, \3 \b, \4 \v}))
(def part2-answer (->> (str/escape part2-input {\r 0, \o 1, \y 2, \g 3, \b 4, \v 5}) (map (comp (fn [x] (- x 48)) int)) (reduce (fn [total x] (+ total (distance (- x total)))) 0)))

(def part2-alt-answer (-> input count (* 6) (- 5)))
part2-alt-answer