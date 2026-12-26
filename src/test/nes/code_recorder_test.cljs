(ns nes.code-recorder-test
  "Recording the code/data log on our own console: a small program with the
  tricky cases in it, and our games' logs against the ones jsnes gives."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.code-log :as cl]
            [nes.emulator :as emu]
            [nes.emulator.jsnes :as jsnes]
            [nes.emulator.machine :as machine]
            [nes.sample-roms :as sample]
            [zeropage.asm :as asm]))

(def ^:private program
  [[:org 0xC000]
   [:label :reset]
   [:lda [:imm 0x80]] [:sta 0x2000]              ; NMIs on (they start in a frame or so)
   [:ldx [:imm 1]] [:lda :table :x]              ; plain data
   [:lda [:imm 0x00]] [:sta 0x10]
   [:lda [:imm 0xC2]] [:sta 0x11]
   [:ldy [:imm 3]] [:lda [:ind 0x10] :y]         ; data at $C203, through a pointer
   [:ldx [:imm 0x20]] [:lda 0xC3F0 :x]           ; data at $C410, after a dummy read of $C310
   ;; two ways of using a jump table
   [:lda [:imm 0xC4]] [:pha] [:lda [:imm 0x7F]] [:pha] [:rts]     ; to $C480
   [:org 0xC480]
   [:label :returned-to]
   [:lda [:imm 0x00]] [:sta 0x12] [:lda [:imm 0xC5]] [:sta 0x13]
   [:jmp [:ind 0x12]]                            ; to $C500
   [:org 0xC500]
   [:label :loop]
   [:jsr :sub]
   [:label :after]
   [:jmp :loop]
   [:label :sub]                                 ; counts its calls in $20-$22
   [:inc 0x20] [:bne :done] [:inc 0x21] [:bne :done] [:inc 0x22]
   [:label :done] [:rts]
   [:label :nmi] [:inc 0x30] [:rti]
   [:label :table] [:db 1 2 3]
   [:org 0xFFFA] [:dw :nmi :reset :nmi]])

(defn- example
  "The program's .nes file, and its labels."
  []
  (let [{:keys [bytes labels]} (asm/assemble program {:org 0xC000})]
    (assert (= 0x4000 (count bytes)))
    {:symbols labels
     :rom (js/Uint8Array.from (clj->js (concat [0x4E 0x45 0x53 0x1A 1 1 0 0 0 0 0 0 0 0 0 0]
                                               bytes (repeat 0x2000 0))))}))

(defn- play
  "`rom` on the console `create` makes, recorded from power on."
  [create rom frames]
  (let [e (create {:on-frame (fn [_])})]
    (emu/load-rom! e rom)
    (emu/log-code! e true)
    (dotimes [_ frames] (emu/frame! e))
    e))

(deftest what-is-what
  (let [{:keys [rom symbols]} (example)
        e (play machine/create rom 120)
        {:keys [flags extra calls frames header-size chr-size recording?]} (emu/code-log e)
        at (fn [addr] (bit-and (if (keyword? addr) (symbols addr) addr) 0x3FFF))
        kind #(bit-and 0x73 (aget flags (at %)))          ; all but the window
        extra-at #(aget extra (at %))
        data cl/flag-data, code cl/flag-code]
    (is (= [16 0x2000 true 120] [header-size chr-size recording? frames]))
    (testing "code: opcodes, operands and immediate values"
      (is (= [code code code] (map kind [:reset (inc (symbols :reset)) (+ 2 (symbols :reset))])))
      (is (= cl/extra-instruction (bit-and 1 (extra-at :reset))))
      (is (zero? (extra-at (inc (symbols :reset))))))
    (testing "data: only the bytes a program really uses"
      (is (= [0 data 0] (map kind [:table (inc (symbols :table)) (+ 2 (symbols :table))])))
      (is (= (bit-or data cl/flag-indirect-data) (kind 0xC203)))
      (is (= data (kind 0xC410)))
      (is (zero? (kind 0xC310)) "a dummy read isn't data"))
    (testing "an interrupt's vector is data"
      (is (= [data data] (map kind [0xFFFA 0xFFFB]))))
    (testing "jump table targets, both ways; a plain RTS isn't one"
      (is (= [(bit-or code cl/flag-indirect-code) (bit-or code cl/flag-indirect-code) code]
             (map kind [:returned-to :loop :after]))))
    (testing "the window each byte was seen in"
      (is (= 0xC500 (cl/cpu-address (aget flags (at :loop)) (at :loop)))))
    (testing "the NMI handler, and the main loop after it"
      (is (= (bit-or cl/extra-instruction cl/extra-nmi) (extra-at :nmi)))
      (is (= (bit-or cl/extra-instruction cl/extra-main) (extra-at :after))))
    (testing "every call is counted, even when an NMI comes just after the JSR"
      (is (pos? (bit-and cl/extra-subroutine (extra-at :sub))))
      (let [counted (reduce #(+ (* 256 %1) (emu/cpu-peek e %2)) 0 [0x22 0x21 0x20])]
        (is (< 100 (emu/cpu-peek e 0x30)) "there were NMIs")
        (is (<= 0 (- (aget calls (at :sub)) counted) 1))))))

(deftest stopping-and-starting
  (let [e (play machine/create (:rom (example)) 5)
        frames #(:frames (emu/code-log e))]
    (emu/log-code! e false)
    (dotimes [_ 5] (emu/frame! e))
    (is (= 5 (frames)) "stopping keeps what's there")
    (is (false? (:recording? (emu/code-log e))))
    (emu/log-code! e true)
    (dotimes [_ 5] (emu/frame! e))
    (is (= 10 (frames)) "and starting again adds to it")
    (emu/clear-code-log! e)
    (is (= 0 (frames)))
    (emu/log-code! e false)
    (emu/clear-code-log! e)
    (is (nil? (emu/code-log e)))))

(defn- differences
  "Offsets where `f` gives different things for our log and jsnes's."
  [ours theirs f]
  (vec (take 5 (filter #(not= (f ours %) (f theirs %)) (range (.-length (:flags ours)))))))

(deftest the-same-as-jsnes
  (doseq [game ["hopper" "tower" "star-run"]]
    (testing game
      (let [rom (sample/rom game)
            make (fn [create] (let [e (create {:on-frame (fn [_])})] (emu/load-rom! e rom) e))
            o (make machine/create), j (make jsnes/create)]
        (machine/match-jsnes! o)
        (dotimes [a 0x800] (emu/cpu-poke! o a (emu/cpu-peek j a)))
        (doseq [e [o j]]
          (emu/log-code! e true)
          (dotimes [i 180]
            (when (= i 60) (emu/button-down! e 1 :start))
            (when (= i 70) (emu/button-up! e 1 :start) (emu/button-down! e 1 :right))
            (emu/frame! e)))
        (let [ours (emu/code-log o), theirs (emu/code-log j)
              flag (fn [bits] (fn [{:keys [flags]} i] (bit-and bits (aget flags i))))]
          (is (< 1000 (:code-bytes (cl/summary ours))))
          (is (= [] (differences ours theirs (flag (bit-or cl/flag-code cl/flag-indirect-code)))) "code")
          (is (= [] (differences ours theirs #(aget (:extra %1) %2))) "instructions, subroutines and where they run")
          (is (= [] (differences ours theirs #(aget (:calls %1) %2))) "calls")
          (testing "jsnes takes some dummy reads for data: we never have more"
            (is (= [] (vec (take 5 (filter #(and (pos? ((flag 2) ours %)) (zero? ((flag 2) theirs %)))
                                           (range (.-length (:flags ours))))))))))))))
