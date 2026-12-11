(ns day5.day5
  (:require
   [clojure.string :as str]
   [clojure.math.combinatorics :as combo]
   [clojure.math :as math]))

;; (def input (-> "day5/input.1" slurp str/split-lines first))

;; (defn convert-to-function [button] 
;;   (cond 
;;     (re-find #"\[(\d)" button) ()))

(defn times-7 [screen] (* 7 screen))
(defn times-9 [screen] (* 9 screen))
(defn backspace [screen] (if (> (count (str screen)) 1) (->> screen str drop-last (apply str) parse-long) 0))
(defn zero-to-nine [screen] (-> screen str (str/replace "0" "9") parse-long))
(defn div-3 [screen] (math/floor-div screen 3))
(defn one-to-nine [screen] (-> screen str (str/replace "1" "9") parse-long))
(defn to-oct [screen] (parse-long (format "%o" screen)))
(defn append-three [screen] (parse-long (str screen 3)))
(defn append-five [screen] (parse-long (str screen 5)))
(defn none [screen] screen)


(def input #{#'times-7 #'times-9 #'backspace #'zero-to-nine #'div-3 #'one-to-nine #'to-oct #'append-three #'append-five #'none})
(def part1-answer (->> 
                   (combo/selections input 3) 
                   (map (fn [[fn1 fn2 fn3]] (-> 0 fn1 fn2 fn3)))
                   set 
                   (apply +)))
part1-answer

(defn length-restrictor [screen fn] (let [output (fn screen)] (if (> (count (str output)) 4) screen output)))

(defn step [screens] (set (for [screen screens, fn input] (length-restrictor screen fn))))

(->> (iterate step #{0})
     (drop 10)
     first
     (apply +))