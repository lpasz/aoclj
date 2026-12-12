(ns aoc26.day12
  (:require [core :as c]
            [clojure.string :as str]
            [clojure.test :as t]))

(defn room-name [rn]
())

(defn parse [p]
(->> (c/get-input p)
(str/split "\n\n") 
(partition 3)
(map (fn [[room-name recursive-mode mundane-mode]]
[] 
))))


(defn part1 [file-path] :part1)

(t/set-test part1
  (t/is (= :boom (part1 "example.txt")))
  (t/is (= :boom (part1 "input.txt"))))

(defn part2 [file-path] :part2)

(t/set-test part2
  (t/is (= :boom (part2 "example.txt")))
  (t/is (= :boom (part2 "input.txt"))))
