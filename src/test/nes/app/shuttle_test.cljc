(ns nes.app.shuttle-test
  (:require [clojure.test :refer [deftest is testing]]
            [nes.app.shuttle :as shuttle]))

(defn- about? [a b] (< (abs (- a b)) 0.001))

(deftest nothing-pressed
  (is (= 0 (shuttle/speed {} 1000 true)))
  (is (nil? (shuttle/depth 0)))
  (is (nil? (shuttle/depth 0.03)) "a trigger at rest isn't always at 0")
  (is (nil? (shuttle/depth nil))))

(deftest triggers
  (let [at (fn [way v live?] (shuttle/speed {way {:since 0 :depth (shuttle/depth v)}} 0 live?))]
    (testing "the further, the faster"
      (doseq [way [:back :forward] live? [true false]]
        (is (apply < (map #(abs (at way % live?)) [0.06 0.2 0.4 0.6 0.8 1.0])))))
    (testing "from a creep to a race"
      (is (< -0.3 (at :back 0.06 true) -0.2))
      (is (about? (- shuttle/fastest) (at :back 1.0 true)))
      (is (about? shuttle/fastest (at :forward 1.0 false))))
    (testing "a running game can't go forward slower than it's going, or so fast"
      (is (<= 1 (at :forward 0.06 true) 1.1))
      (is (about? shuttle/fastest-live (at :forward 1.0 true))))))

(deftest keys-speed-up
  (let [at (fn [way ms live?] (shuttle/speed {way {:since 500}} (+ 500 ms) live?))]
    (is (about? -1 (at :back 0 true)))
    (is (about? -1 (at :back 1000 true)))
    (is (about? -2 (at :back 2000 true)))
    (is (about? (- shuttle/fastest) (at :back 60000 true)))
    (is (about? 1 (at :forward 0 false)))
    (is (about? 2 (at :forward 0 true)))
    (is (about? shuttle/fastest-live (at :forward 60000 true)))))

(deftest the-last-pressed-wins
  (doseq [live? [true false]
          [a b] [[{} {}] [{:depth 0.5} {:depth 1.0}] [{:depth 1.0} {:depth 0.2}] [{} {:depth 0.5}]]
          :let [speed (fn [back forward] (shuttle/speed {:back (assoc a :since back) :forward (assoc b :since forward)}
                                                        1000 live?))]]
    (is (neg? (speed 200 100)))
    (is (pos? (speed 100 200)))
    (is (neg? (speed 100 100)) "back, if it's a tie")))
