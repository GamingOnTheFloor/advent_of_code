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
                          (println location) (map (fn [{location-x :x location-y :y :keys [relative-to relative-x relative-y between-a between-b]}] (cond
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
                                (reduce combine {} (map (fn [{:keys [relative-to relative-x relative-y]}] {relative-to #{{:x (- x relative-x) :y (- y relative-y) :temp "relative"}}}) filtered-links))))

(defn between [map-of-known-locations [_ links]] (let [filtered-links (into #{} (filter #(and (:between-a %) (or (get map-of-known-locations (:between-a %)) (get map-of-known-locations (:between-b %)))) links))
                                                       {:keys [x y]} (first (filter :x links))]
                                                   (reduce combine {} (map (fn [{:keys [between-a between-b]}]
                                                                             (combine (let [{between-x :x between-y :y} (->> between-a map-of-known-locations (filter :x) first)]
                                                                                        (if (-> between-x nil? not)
                                                                                          {between-b #{{:x (+ (* 2 (- x between-x)) between-x)
                                                                                                        :y (+ (* 2 (- y between-y)) between-y) :temp "between-b"}}}
                                                                                          {}))
                                                                              (let [{between-x :x between-y :y} (->> between-b map-of-known-locations (filter :x) first)]
                                                                                (if (-> between-x nil? not)
                                                                                  {between-a #{{:x (+ (* 2 (- x between-x)) between-x)
                                                                                                :y (+ (* 2 (- y between-y)) between-y) :temp "between-a"}}}
                                                                                  {}))))
                                                                           filtered-links))))

(defn between-inverse [map-of-known-locations [_ links]] (let [filtered-links (into #{} (filter #(and (:double-from %) (or (get map-of-known-locations (:double-from %)) (get map-of-known-locations (:double-towards %)))) links))
                                                               {:keys [x y]} (first (filter :x links))]
                                                           (reduce combine {} (map (fn [{:keys [double-from double-towards]}]
                                                                                     (combine (let [{from-x :x from-y :y} (->> double-from map-of-known-locations (filter :x) first)]
                                                                                                (if (-> from-x nil? not)
                                                                                                  {double-towards #{{:x (/ (+ from-x x) 2)
                                                                                                                :y (/ (+ from-y y) 2) :temp "between-inverse"}}}
                                                                                                  {}))
                                                                                              (let [{towards-x :x towards-y :y} (->> double-towards map-of-known-locations (filter :x) first)]
                                                                                                (if (-> towards-x nil? not)
                                                                                                  {double-from #{{:x (+ towards-x (- towards-x x))
                                                                                                                  :y (+ towards-y (- towards-y y)) :temp "betwen-inverse-not"}}}
                                                                                                  {}))))
                                                                                   filtered-links))))

(defn between-path [locations start path]
  (let [{start-x :x start-y :y} (first (filter (fn [{:keys [x y]}] (and (-> x nil? not) (-> y nil? not))) (get locations start)))
        location (get locations (last path))
        previous (if (= 1 (count path)) start (first (take-last 2 path)))
        potential-paths (filter (fn [{:keys [between-a between-b]}] (and (-> between-a nil? not) (-> between-b nil? not) (or (-> between-a (not= previous)) (-> between-b (not= previous))))) location)
        ;; {:keys [between-x between-y]} (some (fn [{:keys [between-x between-y]}] (and (-> between-x nil? not) (-> between-y nil? not))) next)
        ]
       (reduce combine (map 
        (fn [next-location] 
          (let [next (get next-location (first (filter (fn [between] (not= (get next-location between) previous)) [:between-a :between-b])))
                {:keys [x y]} (first (filter (fn [{:keys [x y]}] (and (-> x nil? not) (-> y nil? not))) (get locations next)))]
            (println (count path) location previous potential-paths next x y)
            (if (and (-> x nil? not) (-> y nil? not))
              ;; return map of all location in locations with their updated {:x x :y y}
              (let [vec-path (into [start] (vec path))
                    node-count (count vec-path)
                    x-ratio (/ (- x start-x) node-count)
                    y-ratio (/ (- y start-y) node-count)]
                (reduce combine (map (fn [location] {location #{{:x (+ (* (.indexOf vec-path location) x-ratio) start-x) :y (+ (* (.indexOf vec-path location) y-ratio) start-y)}}}) vec-path)))
              (if (-> next nil? not)
                (between-path locations start (conj (vec path) next))
                {})))) potential-paths))))

(defn coordinate-step [locations] (let [starts (into {} (filter (fn [[_ relations]] (some (fn [{:keys [x y]}] (and (-> x nil? not) (-> y nil? not))) relations)) locations))]
                                    (reduce combine locations (concat 
                                                               (map relative starts)
                                                               (map (partial between starts) starts)
                                                               (map (partial between-inverse starts) starts)))))

(map (partial between {"whatever" #{{:x 0 :y 0}} "Z" #{{:x 4 :y 4}}}) {"whatever" #{{:relative-to "what" :relative-x 1 :relative-y 1} {:relative-to "different-what" :relative-x -1 :relative-y -1} {:not-right "whatever"} {:x 0 :y 0} {:between-a "X" :between-b "Z"}}})

(count (starting-locations (coordinate-step input-both)))

(->> (iterate coordinate-step input-both)
     (drop 17)
     first
     starting-locations
     count
     #_(into {} (filter (fn [[_ location]] (some (fn [{:keys [x y]}] (or (= (type x) clojure.lang.Ratio) (= (type y) clojure.lang.Ratio))) location)))))

(let [{:keys [x y]} (locate input-map "GJMRMM")] (str x "," y))

(def temp {"a" #{{:x -6 :y -6}}
           "b" #{{:between-a "a" :between-b "c"}}
           "c" #{{:between-a "b" :between-b "d"}}
           "d" #{{:between-a "c" :between-b "e"}}
           "e" #{{:between-a "d" :between-b "f"}}
           "f" #{{:between-a "e" :between-b "g"}}
           "g" #{{:x 6 :y 6}}})

(between-path temp "a" ["b"])