(ns nes.app.meter-test
  (:require [clojure.test :refer [deftest is testing]]
            [nes.app.meter :as meter]))

(defn- run
  "`n` ticks, `gap` ms apart, the frames in each taking the times (f i)."
  [state n gap f]
  (reduce (fn [st i] (meter/note st (* gap i) (if (zero? i) [] (f i)))) state (range (inc n))))

(defn- near? [a b] (< (abs (- a b)) 0.001))

(deftest a-second-of-frames
  (testing "nothing to say until a second is up"
    (is (nil? (:reading (run nil 49 20 (constantly [4]))))))
  (testing "a frame every tick, one of them slow"
    (let [{:keys [fps frame-ms worst-ms load display-hz]} (:reading (run nil 50 20 #(if (= % 7) [9] [4])))]
      (is (near? 50 fps))
      (is (near? 4.1 frame-ms))
      (is (near? 9 worst-ms))
      (is (near? 0.205 load))
      (is (near? 50 display-hz))))
  (testing "a display that's twice as fast as the game"
    (let [{:keys [fps display-hz]} (:reading (run nil 100 10 #(if (even? %) [4] [])))]
      (is (near? 50 fps))
      (is (near? 100 display-hz))))
  (testing "fast-forward: several to a tick"
    (is (near? 200 (:fps (:reading (run nil 50 20 (constantly [1 1 1 1])))))))
  (testing "no frames at all"
    (let [{:keys [fps frame-ms load]} (:reading (run nil 50 20 (constantly [])))]
      (is (zero? fps))
      (is (nil? frame-ms))
      (is (zero? load)))))

(deftest each-second-starts-afresh
  (let [st (run nil 50 20 (constantly [4]))]
    (is (near? 50 (:fps (:reading (reduce #(meter/note %1 (+ 1000 (* 40 %2)) [8]) st (range 1 25)))))
        "the last reading, until there's another")
    (is (near? 25 (:fps (:reading (reduce #(meter/note %1 (+ 1000 (* 40 %2)) [8]) st (range 1 26))))))))
