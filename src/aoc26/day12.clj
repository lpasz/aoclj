(ns aoc26.day12
  (:require [core :as c]
            [clojure.string :as str]
            [clojure.test :as t]))

(defn middle-entries [mtx]
  (let [max-x (->> mtx keys (map first) (apply max))
        max-y (->> mtx keys (map second) (apply max))
        mid-x (quot max-x 2)
        mid-y (quot max-y 2)]
    {:up [mid-x 0]
     :left [0 mid-y]
     :down [mid-x max-y]
     :right [max-x mid-y]}))

(defn room-name [rn]
  (first (second (re-matches #"Room \"(.)\":" (str/trim rn)))))

(defn recursive-mode [rm]
  (->> (str/split-lines (str/trim rm))
       (mapv vec)))

(defn mundane-mode [mm]
  (->> (str/trim mm)
       (c/to-matrix)
       (c/filter-by-value #{\.})
       (into (sorted-map))
       (c/matrix-to-unweighted-graph)))

(defn parse [p]
  (->> (str/split (c/get-input p) #"\n\n")
       (partition 3)
       (map (fn [[rn rm mm]]
              [(room-name rn)
               {:recursive-mode (recursive-mode rm) :mundane-mode (mundane-mode mm)}]))
       (into {})))

(defn door-distances [mm]
  (let [mid (middle-entries mm)]
    (->> mid
         (map (fn [[dir coord]]
                (let [g (c/unweighted-graph-distances mm coord)]
                  [dir (->> (dissoc mid dir)
                            (keep (fn [[other-dir other-coord]]
                                    (when-let [d (g other-coord)] [other-dir d])))
                            (into {}))])))
         (into {}))))

(defn mundane-precalc
  "reduces a room to a door-to-door distances"
  [m]
  (update-vals m #(assoc % :distances (door-distances (:mundane-mode %)))))

(defn door-graph [m mtx]
  (->> mtx
       (mapcat (fn [[coord letter]]
                 (->> (get-in m [letter :distances])
                      (c/reject (comp empty? second))
                      (map (fn [[dir row]]
                             [[coord dir]
                              (-> (update-keys row #(vector coord %))
                                  (assoc [(c/move dir coord) (c/oposite-dir dir)] 1))])))))
       (into {})))

(defn recursive-distances
  "reduces a room of rooms, but door-to-door as cost"
  [m rm]
  (let [mtx (c/to-matrix rm)
        g (door-graph m mtx)
        mid (middle-entries mtx)]
    (->> mid
         (map (fn [[dir coord]]
                (let [costs (c/dijkstra-shortest g [coord dir])]
                  [dir (->> (dissoc mid dir)
                            (keep (fn [[other-dir other-coord]]
                                    (let [d (costs [other-coord other-dir] c/inf)]
                                      (when (not= c/inf d) [other-dir d]))))
                            (into {}))])))
         (into {}))))

(defn recursive-precalc [m]
  (update-vals m #(assoc % :distances (recursive-distances m (:recursive-mode %)))))

(defn part1 [file-path]
  (loop [m (mundane-precalc (parse file-path))
         rounds 9]
    (if (zero? rounds)
      (get-in m [\T :distances :left :right])
      (recur (recursive-precalc m) (dec rounds)))))

(t/set-test part1
            (t/is (= 19472200 (part1 "example.txt")))
            (t/is (= 955850249147212 (part1 "input.txt"))))
