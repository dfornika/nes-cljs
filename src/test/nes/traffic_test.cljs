(ns nes.traffic-test
  "Counting the traffic on our own console's bus: the counts are right (as
  jsnes's are, watched the same way), and counting changes nothing."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.emulator :as emu]
            [nes.emulator.jsnes :as jsnes]
            [nes.emulator.machine :as machine]
            [nes.sample-roms :as sample]
            [nes.traffic :as traffic]))

(defn- console
  "`game` on the console `create` makes, 60 frames in."
  [create game watch?]
  (let [pic (atom nil)
        e (create {:on-frame #(reset! pic (js/Uint32Array.from %))})]
    (emu/load-rom! e (sample/rom game))
    (emu/monitor-bus! e watch?)
    (dotimes [_ 60] (emu/frame! e))
    (emu/take-bus-activity! e)
    {:emu e :pic pic}))

(defn- frames! [{e :emu} n]
  (dotimes [_ n] (emu/frame! e))
  (emu/take-bus-activity! e))

(deftest counts
  (let [ours (console machine/create "hopper" true)
        theirs (console jsnes/create "hopper" true)
        o (:counts (frames! ours 8))
        j (:counts (frames! theirs 8))]
    (testing "a frame is 29,780 CPU cycles, and nearly all of them use the bus"
      (is (= 8 (:frames o)))
      (is (< (* 8 25000) (+ (:prgR o) (:ramR o) (:ramW o) (:ppuR o 0)) (* 8 29781))))
    (testing "the rare accesses are the same as jsnes counts"
      (doseq [k [:nmi :dma :padR :padW :apuW :chr :vram :pal :ppuW]]
        (is (= (k j) (k o)) k)))
    (testing "drawing's reads are worked out from the lines drawn"
      (is (= (:vramRender j) (:vramRender o))))))

(deftest log
  (let [{:keys [events]} (frames! (console machine/create "hopper" true) 1)
        dma (filter #(= 0x4014 (:addr %)) events)]
    (is (= 1 (count dma)))
    (is (:write? (first dma)))
    (testing "the game copies its sprites just after the picture ends"
      (is (<= 241 (:scanline (first dma)) 260)))
    (is (every? #(<= -1 (:scanline %) 260) events))))

(deftest one-step
  (let [{e :emu} (console machine/create "hopper" true)
        ;; (the first step after a frame may be the NMI)
        _ (dotimes [_ 3] (emu/step-instruction! e))
        _ (emu/take-bus-activity! e)
        pc (:pc (emu/cpu-state e))
        opcode (emu/cpu-peek e pc)
        _ (emu/step-instruction! e)
        {:keys [accesses dropped]} (emu/take-bus-activity! e)]
    (is (= {:addr pc :value opcode :write? false} (first accesses)))
    (is (<= 2 (count accesses) 14))
    (is (zero? dropped))))

(deftest counting-changes-nothing
  (let [a (console machine/create "hopper" true)
        b (console machine/create "hopper" false)]
    (frames! a 30)
    (is (nil? (frames! b 30)) "nothing to report when it's off")
    (is (= (vec @(:pic a)) (vec @(:pic b))))
    (is (= (emu/cpu-state (:emu a)) (emu/cpu-state (:emu b))))
    (is (every? #(= (emu/cpu-peek (:emu a) %) (emu/cpu-peek (:emu b) %)) (range 0x800)))))

(deftest kept-for-the-next-game
  (let [{e :emu} (console machine/create "hopper" true)]
    (emu/load-rom! e (sample/rom "tower"))
    (emu/frame! e)
    (is (pos? (:prgR (:counts (emu/take-bus-activity! e)))))))

(deftest rings
  (testing "the same access over and over is one entry in the log"
    (let [t (traffic/create)]
      (dotimes [_ 5] (traffic/register! t 0x2002 0x80 false 100))
      (traffic/register! t 0x2002 0x00 false 101)
      (is (= [[0x80 5 100] [0x00 1 101]]
             (map (juxt :value :repeat :scanline) (:events (traffic/take! t)))))
      (is (= [] (:events (traffic/take! t))))))
  (testing "the newest are kept when there are too many"
    (let [t (traffic/create)]
      (dotimes [i 1000]
        (traffic/access! t 0x8000 (bit-and i 0xFF) true)
        (traffic/register! t 0x8000 (bit-and i 0xFF) true 0))
      (let [{:keys [counts events accesses dropped]} (traffic/take! t)
            newest (bit-and 999 0xFF)]
        (is (= {:mapperW 1000} counts))
        (is (= [traffic/log-size newest] [(count events) (:value (peek events))]))
        (is (= [traffic/ring-size newest] [(count accesses) (:value (peek accesses))]))
        (is (= (- 1000 traffic/ring-size) dropped))))))
