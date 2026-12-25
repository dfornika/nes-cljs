(ns nes.app.pace-test
  (:require [clojure.test :refer [deftest is testing]]
            [nes.app.pace :as pace]))

(defn- play
  "Run for `seconds` at `fps`, looking 50 times a second, from `state`."
  [state start seconds fps]
  (reduce (fn [st i]
            (pace/note st (+ start (* 20 i))
                       (- (long (* fps 0.02 i)) (long (* fps 0.02 (max 0 (dec i)))))))
          state (range (inc (* 50 seconds)))))

(deftest slow-or-not
  (testing "full speed"
    (let [s (play nil 0 20 60)]
      (is (not (:slow? s)))
      (is (< 59 (:fps s) 61))))
  (testing "a little under is fine"
    (is (not (:slow? (play nil 0 20 55)))))
  (testing "two thirds of full speed isn't"
    (let [s (play nil 0 20 40)]
      (is (:slow? s))
      (is (< 39 (:fps s) 41))))
  (testing "but it takes more than a few seconds to say so"
    (is (not (:slow? (play nil 0 6 40))))
    (is (:slow? (play nil 0 10 40)))))

(deftest slow-for-a-moment
  (testing "slow only while it warms up"
    (is (not (:slow? (-> nil (play 0 3 20) (play 3020 20 60))))))
  (testing "the page was in the background for a minute"
    (is (not (:slow? (-> nil (play 0 10 60) (play 70000 10 60)))))))
