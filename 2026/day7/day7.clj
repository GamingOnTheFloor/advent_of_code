(ns day7.day7
  (:require
   [clojure.string :as str]))

(def input (-> "day7/input.1" slurp str/split-lines))

(defn keep-conj [the-map addition] (assoc the-map (-> addition keys first) (into [] (conj (get the-map (-> addition keys first)) (-> addition vals first)))))

(defn combine [the-map addition] 
  (apply 
   conj
   the-map
   (map 
    (fn [[location entry-addition]]
      {location (into 
                 #{} 
                 (concat 
                  (get the-map location)
                  entry-addition))}) 
    addition)))

(def input-map (reduce combine (map #(condp re-find %
        #"^(.*) is at (-?\d+),(-?\d+)$" :>> (fn [[_ location x y]] {location #{{:x (parse-long x) :y (parse-long y)}}})
        #"^(.*) is ((?:-|\+)\d+),((?:-|\+)\d+) from (.*)$" :>> (fn [[_ location x y relative-to]] {location #{{:relative-to relative-to :relative-x (parse-long x) :relative-y (parse-long y)}}})
        #"^(.*) is between (.*) and (.*)$" :>> (fn [[_ location between-a between-b]] {location #{{:between-a between-a :between-b between-b}}}))
     input)))

(defn locate [input-map location] (let [options (get input-map location)]
                          (map (fn [{location-x :x location-y :y :keys [relative-to relative-x relative-y between-a between-b]}] (cond
                            location-x {:x location-x :y location-y}
                            relative-to (let [{:keys [x y]} (locate input-map relative-to)] {:x (+ x relative-x) :y (+ y relative-y)})
                            between-a (let [{x-a :x y-a :y} (locate input-map between-a)
                                            {x-b :x y-b :y} (locate input-map between-b)] {:x (/ (+ x-a x-b) 2) :y (/ (+ y-a y-b) 2)})
                            :else {})) options)))

(def part1-answer (let [{:keys [x y]} (locate input-map "SHOVEL")] (str x "," y)))
part1-answer

(def input-reversed (reduce combine (map #(condp re-find %
                                            #"^(.*) is at (-?\d+),(-?\d+)$" :>> (fn [[_ location x y]] {location #{{:x (parse-long x) :y (parse-long y)}}})
                                              #"^(.*) is ((?:-|\+)\d+),((?:-|\+)\d+) from (.*)$" :>> (fn [[_ relative-to x y location]] {location #{{:relative-to relative-to :relative-x (- (parse-long x)) :relative-y (- (parse-long y))}}})
                                              #"^(.*) is between (.*) and (.*)$" :>> (fn [[_ between location-a location-b]] {location-a #{{:double-from location-b :double-towards between}} location-b #{{:double-from location-a :double-towards between}}})
                                              )
                                           input)))

(defn locate-both [input-map location] (let [options (get input-map location) input-map-thinned (dissoc input-map location)]
                          (some (fn [{location-x :x location-y :y :keys [relative-to relative-x relative-y between-a between-b double-from double-towards]}] (cond
                            location-x {:x location-x :y location-y}
                            relative-to (let [{:keys [x y]} (locate-both input-map-thinned relative-to)] (if (-> x nil? not) {:x (+ x relative-x) :y (+ y relative-y)} nil))
                            between-a (let [{x-a :x y-a :y} (locate-both input-map-thinned between-a)
                                            {x-b :x y-b :y} (locate-both input-map-thinned between-b)] (if (and (-> x-a nil? not) (-> x-b nil? not)) {:x (/ (+ x-a x-b) 2) :y (/ (+ y-a y-b) 2)} nil))
                            double-from (let [{x-a :x y-a :y} (locate-both input-map-thinned double-from)
                                              {x-b :x y-b :y} (locate-both input-map-thinned double-towards)] (if (and (-> x-a nil? not) (-> x-b nil? not)) {:x (+ (* 2 (- x-b x-a)) x-a) :y (+ (* 2 (- y-b y-a)) y-a)} nil))
                            :else nil)) options)))
(def input-both (combine input-map input-reversed))

(locate-both input-both "SHOVEL")

(def part2-answer (let [{:keys [x y]} (locate-both input-both "X")] (str x "," y)))
part2-answer

(defn starting-locations [locations] (into {} (filter (fn [[_ relations]] (some (fn [{:keys [x y]}] (and (-> x nil? not) (-> y nil? not))) relations)) locations)))

(count (starting-locations input-both))
(count input-both)
(get (starting-locations input-both) "WGGS")

(defn relative [[_ links]] (let [filtered-links (into #{} (filter :relative-to links))
                                    {:keys [x y]} (first (filter :x links))] 
                                (reduce combine {} (map (fn [{:keys [relative-to relative-x relative-y]}] {relative-to #{{:x (+ relative-x x) :y (+ relative-y y)}}}) filtered-links))))

(defn between [map-of-known-locations [_ links]] (let [filtered-links (into #{} (filter #(and (:between-a %) (or (get map-of-known-locations :between-a) (get map-of-known-locations :between-b))) links))
                                    {:keys [x y]} (first (filter :x links))]
                                (reduce combine {} (map-of-known-locations (fn [{:keys [between-a between-b]}] (if (get map-of-known-locations between-a) {between-b #{{:x () :y ()}}} {between-a #{{:x () :y ()}}})) filtered-links))))

(defn coordinate-step [locations] (let [starts (into {} (filter (fn [[_ relations]] (some (fn [{:keys [x y]}] (and (-> x nil? not) (-> y nil? not))) relations)) locations))]
                                    (reduce combine (reduce combine locations (map relative starts)) (map (partial between starts) starts))))

(map relative {"whatever" #{{:relative-to "what" :relative-x 1 :relative-y 1} {:relative-to "different-what" :relative-x -1 :relative-y -1} {:not-right "whatever"} {:x 1 :y 1}}})

(count (starting-locations (coordinate-step input-both)))

(->> (iterate coordinate-step input-both)
     (drop 5)
     first
     starting-locations
     count)