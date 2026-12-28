(ns day7.day7
  (:require
   [clojure.string :as str]))

(def input (-> "day7/input.1" slurp str/split-lines))

(defn keep-conj [the-map addition] (assoc the-map (-> addition keys first) (into () (conj (get the-map (-> addition keys first)) (-> addition vals first)))))

(def input-map (reduce keep-conj (map #(condp re-find %
        #"^(.*) is at (-?\d+),(-?\d+)$" :>> (fn [[_ location x y]] {location {:x (parse-long x) :y (parse-long y)}})
        #"^(.*) is ((?:-|\+)\d+),((?:-|\+)\d+) from (.*)$" :>> (fn [[_ location x y relative-to]] {location {:relative-to relative-to :relative-x (parse-long x) :relative-y (parse-long y)}})
        #"^(.*) is between (.*) and (.*)$" :>> (fn [[_ location between-a between-b]] {location {:between-a between-a :between-b between-b}}))
     input)))

(defn locate [location] (let [{location-x :x location-y :y :keys [relative-to relative-x relative-y between-a between-b]} (get input-map location)]
                          (println location (get input-map location)) (cond
                            location-x {:x location-x :y location-y}
                            relative-to (let [{:keys [x y]} (locate relative-to)] {:x (+ x relative-x) :y (+ y relative-y)})
                            between-a (let [{x-a :x y-a :y} (locate between-a)
                                            {x-b :x y-b :y} (locate between-b)] {:x (/ (+ x-a x-b) 2) :y (/ (+ y-a y-b) 2)})
                            :else {})))

(def part1-answer (let [{:keys [x y]} (locate "SHOVEL")] (str x "," y)))
part1-answer

(def part2-answer (let [{:keys [x y]} (locate "X")] (str x "," y)))
part2-answer

(filter (fn [[_ {:keys [between-a between-b relative-to]}]] (some true? (map #(= "NDSMC" %) [between-a between-b relative-to]))) input-map) 
(locate "HVVBM")
(locate "MF")

(keep-conj (keep-conj {"X" {:between-a "HVVBM", :between-b "QDTF"}}
      {"MCDW" {:between-a "JRTR", :between-b "DFTCQ"}})
      {"X" {:test "test"}})

(assoc {} "testing" {})
input-map
(input-map "MF")