(ns day4.day4
  (:require
   [clojure.string :as str]))


(def input (-> "day4/input.1" slurp str/split-lines))

(def colors "roygbv")
(def unknown \?)

(defn all-locations [barcode] (filter (fn [[_ char]] (not= char unknown)) (map-indexed vector barcode)))

(defn all-unique-index? [indexed-chars]
  (if (= (count indexed-chars) 0)
    1
    (if
     (apply distinct? (map first indexed-chars))
      (last (last indexed-chars))
      false)))


(def part1-answer (apply + (map #(some
                all-unique-index?
                (map (fn [i]
                       (set (map (fn [[index char]] [(mod index i) char i]) (all-locations %))))
                     (range
                      (count (set (filter (partial not= unknown) %)))
                      (inc (count %))))) input)))
part1-answer

(def part2-answer (let [part2-input (apply str input)] (some
                   all-unique-index?
                   (map (fn [i]
                          (set (map (fn [[index char]] [(mod index i) char i]) (all-locations part2-input))))
                        (range
                         (count (set (filter (partial not= unknown) part2-input)))
                         (inc (count part2-input)))))))
part2-answer