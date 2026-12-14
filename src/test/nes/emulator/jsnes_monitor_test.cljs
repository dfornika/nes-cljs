(ns nes.emulator.jsnes-monitor-test
  "Watching jsnes's bus (the Schematic tab's live traffic): RAM and
  cartridge accesses are only watched in some frames and scaled up, but
  everything else is counted every frame, and a single step is watched in
  full."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.sample-roms :as sample]
            [nes.emulator :as emu]
            [nes.emulator.jsnes :as jsnes]))

(defn- watched-game []
  (let [e (jsnes/create {:on-frame (fn [_])})]
    (emu/load-rom! e (sample/rom "hopper"))
    (emu/monitor-bus! e true)
    (dotimes [_ 30] (emu/frame! e))
    (emu/take-bus-activity! e)
    e))

(deftest bus-traffic
  (let [e (watched-game)]
    (testing "every frame is counted, and RAM and ROM reads are estimated for all of them"
      (dotimes [_ 8] (emu/frame! e))
      (let [{:keys [counts]} (emu/take-bus-activity! e)]
        (is (= 8 (:frames counts)))
        (is (pos? (:prgR counts)))
        (is (pos? (:ramR counts)))
        ;; a frame is 29,780 CPU cycles, and most cycles read ROM or RAM
        (is (< (* 8 10000) (+ (:prgR counts) (:ramR counts) (:ramW counts 0)) (* 8 29781)))))
    (testing "the same estimate, frame after frame"
      (let [per-frame (fn [] (dotimes [_ 4] (emu/frame! e))
                        (/ (:prgR (:counts (emu/take-bus-activity! e))) 4))
            a (per-frame) b (per-frame)]
        (is (< (/ (js/Math.abs (- a b)) a) 0.2))))
    (testing "one instruction stepped is watched in full, whichever frame it's in"
      (dotimes [_ 3]
        (emu/frame! e)
        (emu/take-bus-activity! e)
        (emu/step-instruction! e)
        (let [{:keys [accesses]} (emu/take-bus-activity! e)]
          (is (seq accesses)))))))
