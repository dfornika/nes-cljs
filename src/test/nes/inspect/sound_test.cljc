(ns nes.inspect.sound-test
  (:require [clojure.test :refer [deftest is]]
            [nes.inspect.sound :as sound]))

(deftest notes
  (is (= {:name "A4" :cents 0} (sound/note 440.0)))
  (is (= "C4" (:name (sound/note 261.63))) "middle C")
  (is (= "B3" (:name (sound/note 246.94))) "the octave changes at C")
  (is (= "A#4" (:name (sound/note 466.16))))
  (is (= {:name "A4" :cents 20} (sound/note 445.1))))

(deftest windows
  (let [square (vec (take 200 (cycle (concat (repeat 7 0) (repeat 7 15)))))]
    (doseq [shift (range 14)]
      (is (= (take 50 (cycle (concat (repeat 7 15) (repeat 7 0))))
             (sound/steady-window (subvec square shift (+ shift 150)) 50))
          "the same picture wherever the recording starts")))
  (is (= [3 3 3] (sound/steady-window (vec (repeat 20 3)) 3)) "a flat line"))
