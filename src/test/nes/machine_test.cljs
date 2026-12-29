(ns nes.machine-test
  "Our games on NES.cljs's own console (nes.machine: our CPU and our PPU),
  side by side with jsnes: the same buttons pressed on the same frames,
  then the same RAM and the same picture after every frame, from power on.

  This is the CPU tab's \"Check against jsnes\" (nes.app.console/compare!),
  with the same rules (nes.inspect.compare): what's set up first so the two keep
  in step, and which pixels are left out because jsnes draws them
  differently from a real PPU."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.sample-roms :as sample]
            [nes.inspect.compare :as compare]
            [nes.emulator :as emu]
            [nes.emulator.jsnes :as jsnes]
            [nes.emulator.machine :as machine]
            [nes.machine :as console]
            [zeropage.asm :as asm]))

(defn- pair
  "jsnes and our console, each with `game` (a sample game's name, or a
  .nes file's bytes) loaded, keeping their last
  pictures, set up to keep in step (as nes.app.console/compare! does)."
  [game]
  (let [rom (if (string? game) (sample/rom game) game)
        make (fn [create]
               (let [pic (atom nil)
                     e (create {:on-frame #(reset! pic (js/Uint32Array.from %))})]
                 (emu/load-rom! e rom)
                 {:emu e :pic pic}))
        j (make jsnes/create)
        o (make machine/create)]
    (set! (.. ^js (:nes (:emu j)) -ppu -clipToTvSize) false)
    (machine/match-jsnes! (:emu o))
    (dotimes [a 0x800] (emu/cpu-poke! (:emu o) a (emu/cpu-peek (:emu j) a)))
    {:jsnes j :ours o}))

(defn- play!
  "Run both for `n` frames holding `buttons`. Returns the first frame where
  they differ, as {:frame :ram :pixels}, or nil."
  [{:keys [jsnes ours]} n & buttons]
  (doseq [{e :emu} [jsnes ours] b buttons] (emu/button-down! e 1 b))
  (let [result (loop [k 0]
                 (when (< k n)
                   (emu/frame! (:emu jsnes))
                   (emu/frame! (:emu ours))
                   (let [j (:emu jsnes), o (:emu ours)
                         ram (compare/ram-diffs #(emu/cpu-peek o %) #(emu/cpu-peek j %))
                         px (compare/picture-diffs @(:pic ours) @(:pic jsnes)
                                                   (:mask (emu/ppu-registers j))
                                                   (bit-and (:x (:scroll (emu/ppu-state j))) 7)
                                                   (machine/lines-drawn o))]
                     (if (or (seq ram) (seq px))
                       {:frame k :ram (vec (take 5 ram))
                        :pixels (mapv (fn [i] [(mod i 256) (quot i 256)]) (take 5 px))}
                       (recur (inc k))))))]
    (doseq [{e :emu} [jsnes ours] b buttons] (emu/button-up! e 1 b))
    result))

(defn- play-ram!
  "As `play!`, but comparing only RAM: the first frame where it differs,
  or nil."
  [{:keys [jsnes ours]} n & buttons]
  (doseq [{e :emu} [jsnes ours] b buttons] (emu/button-down! e 1 b))
  (let [result (loop [k 0]
                 (when (< k n)
                   (emu/frame! (:emu jsnes))
                   (emu/frame! (:emu ours))
                   (let [ram (compare/ram-diffs #(emu/cpu-peek (:emu ours) %) #(emu/cpu-peek (:emu jsnes) %))]
                     (if (seq ram)
                       {:frame k :ram (vec (take 5 ram))}
                       (recur (inc k))))))]
    (doseq [{e :emu} [jsnes ours] b buttons] (emu/button-up! e 1 b))
    result))

(deftest hello-world
  (let [p (pair "hello")]
    (is (nil? (play! p 60)))))

(deftest star-hopper
  (let [p (pair "hopper")]
    (is (nil? (play! p 30)) "the title")
    (is (nil? (play! p 5 :start)))
    (is (nil? (play! p 60 :right)) "running")
    (is (nil? (play! p 20 :a :left)) "jumping")
    (is (nil? (play! p 120)) "and on")))

(deftest alienscape
  (let [p (pair "alienscape")]
    (is (nil? (play! p 30)))
    (is (nil? (play! p 5 :start)))
    (is (nil? (play! p 90 :right)))
    (is (nil? (play! p 30 :b)))))

(deftest star-tower
  (let [p (pair "tower")]
    (is (nil? (play! p 30)))
    (is (nil? (play! p 5 :start)))
    (is (nil? (play! p 60 :right)))
    (is (nil? (play! p 40 :up)))))

(deftest star-run
  (testing "scrolling, with columns streamed in during vertical blank"
    (let [p (pair "star-run")]
      (is (nil? (play! p 30)))
      (is (nil? (play! p 5 :start)))
      (is (nil? (play! p 300 :right)))
      (is (nil? (play! p 30 :a :right))))))

(def ^:private fs (js/require "fs"))

(deftest the-240p-test-suite
  ;; Mapper 2 (UxROM): 64 KB of program in four 16 KB banks, switched as
  ;; it moves between its menu and its tests. RAM is compared every frame,
  ;; which is what the mapper decides: the wrong bank would run the wrong
  ;; code. The pictures aren't compared here, because jsnes draws two
  ;; things in this ROM differently from our PPU, and which of them is
  ;; right is a separate question (TODO.md, under step 7): line 0, which
  ;; jsnes leaves black, and the 8x16 sprites from tile RAM that make up
  ;; the title screen's character, which jsnes draws scrambled.
  (let [p (pair (js/Uint8Array. (.readFileSync fs "resources/public/roms/240p/240pee.nes")))
        ^js m (.-m ^js (.-state (:emu (:ours p))))
        banks (atom #{})
        same-ram? (fn [n & buttons]
                    (let [d (apply play-ram! p n buttons)]
                      (swap! banks conj (.-bank ^js (:cart m)))
                      (nil? d)))]
    (is (same-ram? 90) "the title and the menu")
    (doseq [[n test] [[1 "the first test"] [2 "the second"] [4 "the fourth"]]]
      (dotimes [_ n] (is (same-ram? 4 :down)) (is (same-ram? 4)))
      (is (same-ram? 4 :a))
      (is (same-ram? 120) test)
      (is (same-ram? 4 :b) "and back to the menu")
      (is (same-ram? 30)))
    (is (< 1 (count @banks)) (str "it switched banks: " (sort @banks)))))

(defn- made-up-tiles
  "`banks` 8 KB banks of tile ROM, 512 tiles each (a screen uses the first
  256): a different made-up pattern in each half of each, but the half's
  tile 0 always blank."
  [banks]
  (for [b (range banks), t (range 512)
        :let [half (quot t 256)]
        plane (range 2), row (range 8)]
    (if (zero? (mod t 256))
      0
      (bit-and 0xFF (if (zero? plane)
                      (+ (* t 7) (* row 13) (* b 61) (* half 37))
                      (bit-xor (+ (* t 3) (* row 5) (* b 101) (* half 59)) 0x55))))))

(defn- cnrom-test-rom
  "A tiny mapper 3 (CNROM) program, as an iNES file: it fills the screen
  with all 256 tiles, then every 16 frames switches to the next of four
  8 KB tile banks. Each bank's tiles are a different made-up pattern, so
  each switch changes the whole picture.

  Except the top row of tiles, which is tile 0, blank in every bank: jsnes
  leaves line 0 black where our PPU draws it, and which is right is an
  open question (TODO.md, under step 7)."
  []
  (let [ppu {:ctrl 0x2000 :mask 0x2001 :status 0x2002 :scroll 0x2005 :addr 0x2006 :data 0x2007
             :frames 0x00}
        set-addr (fn [a] [[:lda [:imm (bit-shift-right a 8)]] [:sta :addr]
                          [:lda [:imm (bit-and a 0xFF)]] [:sta :addr]])
        program [[:label :reset]
                 [:sei] [:cld] [:ldx [:imm 0xFF]] [:txs]
                 [:lda [:imm 0]] [:sta :frames]
                 ;; wait for the PPU to warm up: two vblanks
                 [:bit :status]
                 [:label :vblank-1] [:bit :status] [:bpl :vblank-1]
                 [:label :vblank-2] [:bit :status] [:bpl :vblank-2]
                 ;; all 32 palette entries
                 (set-addr 0x3F00)
                 [:ldx [:imm 0]]
                 [:label :palette] [:lda :colours :x] [:sta :data] [:inx] [:cpx [:imm 32]] [:bne :palette]
                 ;; nametable 0 and its attributes (1 KB): a row of tile 0,
                 ;; then 0, 1, ... 255 over and over
                 (set-addr 0x2000)
                 [:lda [:imm 0]] [:ldx [:imm 32]]
                 [:label :top-row] [:sta :data] [:dex] [:bne :top-row]
                 [:ldy [:imm 3]]
                 [:label :page] [:ldx [:imm 0]]
                 [:label :tile] [:txa] [:sta :data] [:inx] [:bne :tile]
                 [:dey] [:bne :page]
                 [:label :last-part] [:txa] [:sta :data] [:inx] [:cpx [:imm 224]] [:bne :last-part]
                 ;; turn the screen on in vblank, as games do
                 [:label :vblank-3] [:bit :status] [:bpl :vblank-3]
                 [:lda [:imm 0]] [:sta :scroll] [:sta :scroll]
                 [:lda [:imm 0x80]] [:sta :ctrl]          ; NMI on
                 [:lda [:imm 0x0A]] [:sta :mask]          ; background on
                 [:label :forever] [:jmp :forever]
                 [:label :nmi]
                 [:inc :frames]
                 [:lda :frames] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:and [:imm 3]]
                 ;; write the bank number over a byte that holds it already
                 ;; (on a real board, ROM and mapper both answer the write)
                 [:tax] [:lda :banks :x] [:sta :banks :x]
                 [:rti]
                 [:label :banks] [:db 0 1 2 3]
                 [:label :colours] [:db (repeat 2 [0x0F 0x16 0x2A 0x12 0x0F 0x27 0x1A 0x02
                                                   0x0F 0x30 0x21 0x14 0x0F 0x19 0x28 0x06])]
                 [:org 0xFFFA] [:dw :nmi :reset :nmi]]
        prg (:bytes (asm/assemble program {:org 0xC000 :symbols ppu}))
        chr (made-up-tiles 4)]
    (assert (= 0x4000 (count prg)))
    (assert (= (* 4 0x2000) (count chr)))
    (js/Uint8Array.from (clj->js (concat [0x4E 0x45 0x53 0x1A 1 4 0x30 0 0 0 0 0 0 0 0 0] prg chr)))))

(deftest cnrom
  ;; Mapper 3 (CNROM): the tiles switch, so this compares the pictures
  ;; (and RAM) with jsnes every frame, through all four tile banks and
  ;; back to the first. Each look is taken between two switches (a
  ;; picture shows the bank from before the frame's NMI).
  (let [p (pair (cnrom-test-rom))
        ^js m (.-m ^js (.-state (:emu (:ours p))))
        seen (atom {})]                         ; bank -> the picture's hash
    (is (nil? (play! p 8)) "the first 8 frames")
    (dotimes [i 5]
      (is (nil? (play! p 16)) (str "16 more frames, " (inc i) " switches in"))
      (swap! seen assoc (.-bank ^js (:cart m)) (hash (vec @(:pic (:ours p))))))
    (is (= #{0 1 2 3} (set (keys @seen))) "it used all four tile banks")
    (is (= 4 (count (set (vals @seen)))) "and each looked different")))

(defn- mmc1-test-rom
  "A tiny mapper 1 (MMC1) program, as an iNES file, that uses each of
  the chip's registers. Every 16 frames it takes the next of eight steps,
  k = 0-7, and in its NMI handler:

    - switches program bank k in at $8000, and copies the byte there (each
      bank's number) to RAM at $10, so the RAM shows the switch
    - switches 4 KB tile bank k in at $0000 and bank 7 - k at $1000, and
      draws the background with the first for even k, the second for odd
    - sets vertical mirroring for k = 0-3 and horizontal for 4-7, while
      the screen shows the nametable at $2400: that's its own memory with
      vertical mirroring, and the same as $2000 with horizontal, and the
      two are filled differently

  It stays where jsnes and a real MMC1 agree (see nes.cartridge/Mmc1):
  program mode 3, 4 KB tiles, mirroring 2 and 3. And the top row of tiles
  is blank, as in `cnrom-test-rom`."
  []
  (let [syms {:ctrl 0x2000 :mask 0x2001 :status 0x2002 :scroll 0x2005 :addr 0x2006 :data 0x2007
              :frames 0x00 :k 0x01 :bank-byte 0x10}
        set-addr (fn [a] [[:lda [:imm (bit-shift-right a 8)]] [:sta :addr]
                          [:lda [:imm (bit-and a 0xFF)]] [:sta :addr]])
        ;; A into the MMC1 register at `reg`: five writes, a bit each
        mmc1! (fn [reg] (concat (apply concat (repeat 4 [[:sta reg] [:lsr :a]])) [[:sta reg]]))
        ;; a nametable and its attributes (1 KB) from $2000 or $2400: a row
        ;; of tile 0, then the tiles counting up (or down, with `flip`)
        fill (fn [label flip]
               (let [l #(keyword (str (name label) "-" %))]
                 [(set-addr (if (zero? flip) 0x2000 0x2400))
                  [:lda [:imm 0]] [:ldx [:imm 32]]
                  [:label (l "top")] [:sta :data] [:dex] [:bne (l "top")]
                  [:ldy [:imm 3]]
                  [:label (l "page")] [:ldx [:imm 0]]
                  [:label (l "tile")] [:txa] [:eor [:imm flip]] [:sta :data] [:inx] [:bne (l "tile")]
                  [:dey] [:bne (l "page")]
                  [:label (l "end")] [:txa] [:eor [:imm flip]] [:sta :data] [:inx] [:cpx [:imm 224]] [:bne (l "end")]]))
        program [[:label :reset]
                 [:sei] [:cld] [:ldx [:imm 0xFF]] [:txs]
                 [:lda [:imm 0]] [:sta :frames]
                 [:bit :status]
                 [:label :vblank-1] [:bit :status] [:bpl :vblank-1]
                 [:label :vblank-2] [:bit :status] [:bpl :vblank-2]
                 ;; start the MMC1 over, then: 4 KB tiles, program mode 3,
                 ;; vertical mirroring; tile banks 0 and 7
                 [:lda [:imm 0x80]] [:sta 0x8000]
                 [:lda [:imm 0x1E]] (mmc1! 0x8000)
                 [:lda [:imm 0]] (mmc1! 0xA000)
                 [:lda [:imm 7]] (mmc1! 0xC000)
                 (set-addr 0x3F00)
                 [:ldx [:imm 0]]
                 [:label :palette] [:lda :colours :x] [:sta :data] [:inx] [:cpx [:imm 32]] [:bne :palette]
                 (fill :nt0 0)
                 (fill :nt1 0xFF)
                 [:label :vblank-3] [:bit :status] [:bpl :vblank-3]
                 [:lda [:imm 0]] [:sta :scroll] [:sta :scroll]
                 [:lda [:imm 0x81]] [:sta :ctrl]          ; NMI on, the nametable at $2400
                 [:lda [:imm 0x0A]] [:sta :mask]          ; background on
                 [:label :forever] [:jmp :forever]
                 [:label :nmi]
                 [:inc :frames]
                 [:lda :frames] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:and [:imm 7]] [:sta :k]
                 (mmc1! 0xE000)                           ; program bank k
                 [:lda 0x8000] [:sta :bank-byte]
                 [:lda :k] (mmc1! 0xA000)                 ; tiles k at $0000
                 [:lda [:imm 7]] [:sec] [:sbc :k] (mmc1! 0xC000) ; and 7 - k at $1000
                 [:lda :k] [:lsr :a] [:lsr :a] [:clc] [:adc [:imm 0x1E]] (mmc1! 0x8000) ; mirroring
                 [:lda :k] [:and [:imm 1]] [:asl :a] [:asl :a] [:asl :a] [:asl :a]
                 [:ora [:imm 0x81]] [:sta :ctrl]          ; which tiles the background uses
                 [:rti]
                 [:label :colours] [:db (repeat 2 [0x0F 0x16 0x2A 0x12 0x0F 0x27 0x1A 0x02
                                                   0x0F 0x30 0x21 0x14 0x0F 0x19 0x28 0x06])]
                 [:org 0xFFFA] [:dw :nmi :reset :nmi]]
        code (:bytes (asm/assemble program {:org 0xC000 :symbols syms}))
        ;; eight 16 KB banks: 0-6 filled with their number, 7 the code
        prg (concat (for [b (range 7), _ (range 0x4000)] b) code)
        ;; eight 4 KB tile banks, 256 tiles each, tile 0 blank in all
        chr (for [b (range 8), t (range 256), plane (range 2), row (range 8)]
              (if (zero? t)
                0
                (bit-and 0xFF (if (zero? plane)
                                (+ (* t 7) (* row 13) (* b 61))
                                (bit-xor (+ (* t 3) (* row 5) (* b 101)) 0x55)))))]
    (assert (= 0x4000 (count code)))
    (assert (= (* 8 0x1000) (count chr)))
    (js/Uint8Array.from (clj->js (concat [0x4E 0x45 0x53 0x1A 8 4 0x10 0 0 0 0 0 0 0 0 0] prg chr)))))

(deftest mmc1
  ;; Mapper 1 (MMC1): program banks, tile banks and mirroring all switch.
  ;; Compared with jsnes every frame (RAM and picture) through all eight
  ;; steps, each look taken between two switches, as in `cnrom`.
  (let [p (pair (mmc1-test-rom))
        ^js m (.-m ^js (.-state (:emu (:ours p))))
        seen (atom {})]                         ; program bank -> the picture's hash
    (is (nil? (play! p 8)) "the first 8 frames")
    (dotimes [i 9]
      (is (nil? (play! p 16)) (str "16 more frames, " (inc i) " switches in"))
      (swap! seen assoc (.-prg-bank ^js (:cart m)) (hash (vec @(:pic (:ours p))))))
    (is (= (set (range 8)) (set (keys @seen))) "it went through all eight steps")
    (is (= 8 (count (set (vals @seen)))) "and each looked different")))

(defn- mmc3-test-rom
  "A tiny mapper 4 (MMC3) program, as an iNES file, in the style of
  `mmc1-test-rom`. Every 16 frames it takes the next of eight steps,
  k = 0-7, and in its NMI handler:

    - switches 8 KB program banks k mod 4 in at $8000 and k mod 4 + 2 at
      $A000 (R6, R7), and copies the first byte of each (the bank's
      number) to RAM at $10 and $11
    - switches tiles: 2 KB banks 2k and 2k + 16 (R0, R1), and 1 KB banks
      32 + k, 40 + k, 48 + k, 56 + k (R2-R5); for k = 4-7 with the two
      halves of the pattern tables swapped (bank select bit 7)
    - draws the background from $0000 for even k, $1000 for odd
    - sets vertical mirroring for even k, horizontal for odd, while the
      screen shows the nametable at $2400 (as in `mmc1-test-rom`)

  Its line counter's interrupts stay off: jsnes's MMC3 counts lines its
  own way (see nes.cartridge/Mmc3), and blargg's mmc3_test_2 ROMs check
  ours."
  []
  (let [syms {:ctrl 0x2000 :mask 0x2001 :status 0x2002 :scroll 0x2005 :addr 0x2006 :data 0x2007
              :frames 0x00 :k 0x01 :swap 0x02 :bank-bytes 0x10}
        set-addr (fn [a] [[:lda [:imm (bit-shift-right a 8)]] [:sta :addr]
                          [:lda [:imm (bit-and a 0xFF)]] [:sta :addr]])
        ;; A into bank register `r` (with the swap bit)
        bank! (fn [r] [[:pha] [:lda [:imm r]] [:ora :swap] [:sta 0x8000] [:pla] [:sta 0x8001]])
        fill (fn [label flip]
               (let [l #(keyword (str (name label) "-" %))]
                 [(set-addr (if (zero? flip) 0x2000 0x2400))
                  [:lda [:imm 0]] [:ldx [:imm 32]]
                  [:label (l "top")] [:sta :data] [:dex] [:bne (l "top")]
                  [:ldy [:imm 3]]
                  [:label (l "page")] [:ldx [:imm 0]]
                  [:label (l "tile")] [:txa] [:eor [:imm flip]] [:sta :data] [:inx] [:bne (l "tile")]
                  [:dey] [:bne (l "page")]
                  [:label (l "end")] [:txa] [:eor [:imm flip]] [:sta :data] [:inx] [:cpx [:imm 224]] [:bne (l "end")]]))
        ;; all the bank registers for step k (in A)
        banks [[:sta :k]
               [:and [:imm 4]] [:asl :a] [:asl :a] [:asl :a] [:asl :a] [:asl :a] [:sta :swap]
               [:lda :k] [:and [:imm 3]] (bank! 6)
               [:lda :k] [:and [:imm 3]] [:clc] [:adc [:imm 2]] (bank! 7)
               [:lda 0x8000] [:sta :bank-bytes]
               [:lda 0xA000] [:sta (inc 0x10)]
               [:lda :k] [:asl :a] (bank! 0)
               [:lda :k] [:asl :a] [:clc] [:adc [:imm 16]] (bank! 1)
               [:lda :k] [:clc] [:adc [:imm 32]] (bank! 2)
               [:lda :k] [:clc] [:adc [:imm 40]] (bank! 3)
               [:lda :k] [:clc] [:adc [:imm 48]] (bank! 4)
               [:lda :k] [:clc] [:adc [:imm 56]] (bank! 5)]
        program [[:label :reset]
                 [:sei] [:cld] [:ldx [:imm 0xFF]] [:txs]
                 [:lda [:imm 0]] [:sta :frames] [:sta 0xE000]   ; line counter interrupts off
                 [:bit :status]
                 [:label :vblank-1] [:bit :status] [:bpl :vblank-1]
                 [:label :vblank-2] [:bit :status] [:bpl :vblank-2]
                 [:lda [:imm 0]] [:sta 0xA000]                  ; vertical mirroring
                 [:lda [:imm 0]] banks
                 (set-addr 0x3F00)
                 [:ldx [:imm 0]]
                 [:label :palette] [:lda :colours :x] [:sta :data] [:inx] [:cpx [:imm 32]] [:bne :palette]
                 (fill :nt0 0)
                 (fill :nt1 0xFF)
                 [:label :vblank-3] [:bit :status] [:bpl :vblank-3]
                 [:lda [:imm 0]] [:sta :scroll] [:sta :scroll]
                 [:lda [:imm 0x81]] [:sta :ctrl]          ; NMI on, the nametable at $2400
                 [:lda [:imm 0x0A]] [:sta :mask]          ; background on
                 [:label :forever] [:jmp :forever]
                 [:label :nmi]
                 [:inc :frames]
                 [:lda :frames] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:and [:imm 7]]
                 banks
                 [:lda :k] [:and [:imm 1]] [:sta 0xA000]  ; mirroring
                 [:lda :k] [:and [:imm 1]] [:asl :a] [:asl :a] [:asl :a] [:asl :a]
                 [:ora [:imm 0x81]] [:sta :ctrl]          ; which tiles the background uses
                 [:rti]
                 [:label :colours] [:db (repeat 2 [0x0F 0x16 0x2A 0x12 0x0F 0x27 0x1A 0x02
                                                   0x0F 0x30 0x21 0x14 0x0F 0x19 0x28 0x06])]
                 [:org 0xFFFA] [:dw :nmi :reset :nmi]]
        code (:bytes (asm/assemble program {:org 0xC000 :symbols syms}))
        ;; eight 8 KB banks: 0-5 filled with their number, 6 and 7 the code
        prg (concat (for [b (range 6), _ (range 0x2000)] b) code)
        ;; 64 banks of 1 KB, 64 tiles each, tile 0 blank in all
        chr (for [b (range 64), t (range 64), plane (range 2), row (range 8)]
              (if (zero? t)
                0
                (bit-and 0xFF (if (zero? plane)
                                (+ (* t 7) (* row 13) (* b 61))
                                (bit-xor (+ (* t 3) (* row 5) (* b 101)) 0x55)))))]
    (assert (= 0x4000 (count code)))
    (assert (= 0x10000 (count chr)))
    (js/Uint8Array.from (clj->js (concat [0x4E 0x45 0x53 0x1A 4 8 0x40 0 0 0 0 0 0 0 0 0] prg chr)))))

(deftest mmc3
  ;; Mapper 4 (MMC3): program banks, tile banks (1 and 2 KB, and the swap)
  ;; and mirroring. Compared with jsnes every frame (RAM and picture)
  ;; through all eight steps, each look taken between two switches.
  (let [p (pair (mmc3-test-rom))
        seen (atom {})]                         ; k -> the picture's hash
    (is (nil? (play! p 8)) "the first 8 frames")
    (dotimes [i 9]
      (is (nil? (play! p 16)) (str "16 more frames, " (inc i) " switches in"))
      (swap! seen assoc (emu/cpu-peek (:emu (:ours p)) 0x01) (hash (vec @(:pic (:ours p))))))
    (is (= (set (range 8)) (set (keys @seen))) "it went through all eight steps")
    (is (= 8 (count (set (vals @seen)))) "and each looked different")))

(defn- axrom-test-rom
  "A tiny mapper 7 (AxROM) program, as an iNES file, in the style of
  `mmc1-test-rom`. It fills tile RAM with made-up tiles and draws a
  different picture on each of the two screens. Then every 16 frames it
  takes the next of eight steps, k = 0-7, in its NMI handler: program bank
  k mod 4, the second screen for k = 4-7, and the first byte at $8000 (the
  bank's number) copied to RAM at $10. The program is in all four banks,
  as it has to be."
  []
  (let [syms {:ctrl 0x2000 :mask 0x2001 :status 0x2002 :scroll 0x2005 :addr 0x2006 :data 0x2007
              :frames 0x00 :k 0x01 :hi 0x02 :bank-byte 0x10}
        set-addr (fn [a] [[:lda [:imm (bit-shift-right a 8)]] [:sta :addr]
                          [:lda [:imm (bit-and a 0xFF)]] [:sta :addr]])
        ;; the screen picked by `screen`: a blank top row, then tiles 0-255
        ;; over and over, each number XORed with `flip`
        fill (fn [label screen flip]
               (let [l #(keyword (str (name label) "-" %))]
                 [[:lda [:imm screen]] [:sta 0x8000]
                  (set-addr 0x2000)
                  [:lda [:imm 0]] [:ldx [:imm 32]]
                  [:label (l "top")] [:sta :data] [:dex] [:bne (l "top")]
                  [:ldy [:imm 3]]
                  [:label (l "page")] [:ldx [:imm 0]]
                  [:label (l "tile")] [:txa] [:eor [:imm flip]] [:sta :data] [:inx] [:bne (l "tile")]
                  [:dey] [:bne (l "page")]
                  [:label (l "end")] [:txa] [:eor [:imm flip]] [:sta :data] [:inx] [:cpx [:imm 224]] [:bne (l "end")]]))
        program [[:label :reset]
                 [:sei] [:cld] [:ldx [:imm 0xFF]] [:txs]
                 [:lda [:imm 0]] [:sta :frames]
                 [:bit :status]
                 [:label :vblank-1] [:bit :status] [:bpl :vblank-1]
                 [:label :vblank-2] [:bit :status] [:bpl :vblank-2]
                 (set-addr 0x3F00)
                 [:ldx [:imm 0]]
                 [:label :palette] [:lda :colours :x] [:sta :data] [:inx] [:cpx [:imm 32]] [:bne :palette]
                 ;; tiles: 16 pages, each byte its place in the page XOR the
                 ;; page's number; tile 0 blank
                 (set-addr 0x0000)
                 [:ldx [:imm 16]] [:lda [:imm 0]]
                 [:label :blank] [:sta :data] [:dex] [:bne :blank]
                 [:ldx [:imm 16]] [:sta :hi]
                 [:label :tiles] [:txa] [:eor :hi] [:sta :data] [:inx] [:bne :tiles]
                 [:inc :hi] [:lda :hi] [:cmp [:imm 16]] [:bne :tiles]
                 (fill :screen-0 0x00 0)
                 (fill :screen-1 0x10 0x5F)
                 [:label :vblank-3] [:bit :status] [:bpl :vblank-3]
                 [:lda [:imm 0]] [:sta :scroll] [:sta :scroll]
                 [:lda [:imm 0x80]] [:sta :ctrl]          ; NMI on
                 [:lda [:imm 0x0A]] [:sta :mask]          ; background on
                 [:label :forever] [:jmp :forever]
                 [:label :nmi]
                 [:inc :frames]
                 [:lda :frames] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:and [:imm 7]] [:sta :k]
                 [:tax] [:lda :steps :x] [:sta 0x8000]
                 [:lda 0x8000] [:sta :bank-byte]
                 [:rti]
                 [:label :steps] [:db 0x00 0x01 0x02 0x03 0x10 0x11 0x12 0x13]
                 [:label :colours] [:db (repeat 2 [0x0F 0x16 0x2A 0x12 0x0F 0x27 0x1A 0x02
                                                   0x0F 0x30 0x21 0x14 0x0F 0x19 0x28 0x06])]
                 [:org 0xFFFA] [:dw :nmi :reset :nmi]]
        code (:bytes (asm/assemble program {:org 0xC000 :symbols syms}))]
    (assert (= 0x4000 (count code)))
    (js/Uint8Array.from
     (clj->js (concat [0x4E 0x45 0x53 0x1A 8 0 0x70 0 0 0 0 0 0 0 0 0]
                      (mapcat (fn [b] (concat (repeat 0x4000 b) code)) (range 4)))))))

(deftest axrom
  ;; Mapper 7 (AxROM): the whole program switches, and the screen. Compared
  ;; with jsnes every frame (RAM and picture) through all eight steps.
  (let [p (pair (axrom-test-rom))
        seen (atom {})]                         ; k -> [the bank's number, the picture's hash]
    (is (nil? (play! p 8)) "the first 8 frames")
    (dotimes [i 9]
      (is (nil? (play! p 16)) (str "16 more frames, " (inc i) " switches in"))
      (swap! seen assoc (emu/cpu-peek (:emu (:ours p)) 0x01)
             [(emu/cpu-peek (:emu (:ours p)) 0x10) (hash (vec @(:pic (:ours p))))]))
    (is (= (set (range 8)) (set (keys @seen))) "it went through all eight steps")
    (is (= [0 1 2 3 0 1 2 3] (map #(first (@seen %)) (range 8))) "the right bank each time")
    (is (apply = (map #(second (@seen %)) (range 4))))
    (is (apply = (map #(second (@seen %)) (range 4 8))))
    (is (not= (second (@seen 0)) (second (@seen 4))) "two screens, two pictures")))

(defn- gxrom-test-rom
  "A tiny mapper 66 (GxROM) program, as an iNES file, in the style of
  `cnrom-test-rom` (whose tiles it uses) and `axrom-test-rom`. Every 16
  frames it takes the next of eight steps, k = 0-7, in its NMI handler: a
  program bank and a tile bank, in one write, and the first byte at $8000
  (the program bank's number) copied to RAM at $10. The program is in all
  four banks, as it has to be."
  []
  (let [syms {:ctrl 0x2000 :mask 0x2001 :status 0x2002 :scroll 0x2005 :addr 0x2006 :data 0x2007
              :frames 0x00 :k 0x01 :bank-byte 0x10}
        set-addr (fn [a] [[:lda [:imm (bit-shift-right a 8)]] [:sta :addr]
                          [:lda [:imm (bit-and a 0xFF)]] [:sta :addr]])
        program [[:label :reset]
                 [:sei] [:cld] [:ldx [:imm 0xFF]] [:txs]
                 [:lda [:imm 0]] [:sta :frames]
                 [:bit :status]
                 [:label :vblank-1] [:bit :status] [:bpl :vblank-1]
                 [:label :vblank-2] [:bit :status] [:bpl :vblank-2]
                 (set-addr 0x3F00)
                 [:ldx [:imm 0]]
                 [:label :palette] [:lda :colours :x] [:sta :data] [:inx] [:cpx [:imm 32]] [:bne :palette]
                 ;; a blank top row, then tiles 0-255 over and over
                 (set-addr 0x2000)
                 [:lda [:imm 0]] [:ldx [:imm 32]]
                 [:label :top-row] [:sta :data] [:dex] [:bne :top-row]
                 [:ldy [:imm 3]]
                 [:label :page] [:ldx [:imm 0]]
                 [:label :tile] [:txa] [:sta :data] [:inx] [:bne :tile]
                 [:dey] [:bne :page]
                 [:label :last-part] [:txa] [:sta :data] [:inx] [:cpx [:imm 224]] [:bne :last-part]
                 [:label :vblank-3] [:bit :status] [:bpl :vblank-3]
                 [:lda [:imm 0]] [:sta :scroll] [:sta :scroll]
                 [:lda [:imm 0x80]] [:sta :ctrl]          ; NMI on
                 [:lda [:imm 0x0A]] [:sta :mask]          ; background on
                 [:label :forever] [:jmp :forever]
                 [:label :nmi]
                 [:inc :frames]
                 [:lda :frames] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:and [:imm 7]] [:sta :k]
                 ;; over a byte that holds the number already, as games do
                 [:tax] [:lda :steps :x] [:sta :steps :x]
                 [:lda 0x8000] [:sta :bank-byte]
                 [:rti]
                 ;; program bank in the high half, tile bank in the low
                 [:label :steps] [:db 0x00 0x11 0x22 0x33 0x01 0x12 0x23 0x30]
                 [:label :colours] [:db (repeat 2 [0x0F 0x16 0x2A 0x12 0x0F 0x27 0x1A 0x02
                                                   0x0F 0x30 0x21 0x14 0x0F 0x19 0x28 0x06])]
                 [:org 0xFFFA] [:dw :nmi :reset :nmi]]
        code (:bytes (asm/assemble program {:org 0xC000 :symbols syms}))]
    (assert (= 0x4000 (count code)))
    (js/Uint8Array.from
     (clj->js (concat [0x4E 0x45 0x53 0x1A 8 4 0x20 0x40 0 0 0 0 0 0 0 0]
                      (mapcat (fn [b] (concat (repeat 0x4000 b) code)) (range 4))
                      (made-up-tiles 4))))))

(deftest gxrom
  ;; Mapper 66 (GxROM): the whole program switches, and all the tiles.
  ;; Compared with jsnes every frame (RAM and picture) through all eight steps.
  (let [p (pair (gxrom-test-rom))
        seen (atom {})]                         ; k -> [the bank's number, the picture's hash]
    (is (nil? (play! p 8)) "the first 8 frames")
    (dotimes [i 9]
      (is (nil? (play! p 16)) (str "16 more frames, " (inc i) " switches in"))
      (swap! seen assoc (emu/cpu-peek (:emu (:ours p)) 0x01)
             [(emu/cpu-peek (:emu (:ours p)) 0x10) (hash (vec @(:pic (:ours p))))]))
    (is (= (set (range 8)) (set (keys @seen))) "it went through all eight steps")
    (is (= [0 1 2 3 0 1 2 3] (map #(first (@seen %)) (range 8))) "the right program bank each time")
    (let [pictures (mapv #(second (@seen %)) (range 8))]
      (is (= 4 (count (set pictures))) "four tile banks, four pictures")
      (is (= (map pictures [0 1 2 3]) (map pictures [7 4 5 6])) "whichever program bank they're with"))))

(defn- mmc2-test-rom
  "A tiny mapper 9 (MMC2) program, as an iNES file, in the style of
  `mmc1-test-rom`. The background's tiles are at $1000, and every row but
  the blank top one has tile $FD in column 8 and tile $FE in column 20: so
  columns 9 to 20 come from one bank and the rest from another, on every
  line. The two nametables differ, and it shows the one at $2400, so the
  mirroring shows too. Every 16 frames it takes the next of eight steps,
  k = 0-7, in its NMI handler: a new number in each register, and the first
  bytes at $8000 and $A000 (their 8 KB banks' numbers) copied to RAM at $10
  and $11.

  (The tiles are at $1000 as there every row of the signal tiles counts. At
  $0000 only the top row does, and jsnes, which keeps a row of tiles from
  its first line, gets the other seven lines wrong.)"
  []
  (let [syms {:ctrl 0x2000 :mask 0x2001 :status 0x2002 :scroll 0x2005 :addr 0x2006 :data 0x2007
              :frames 0x00 :k 0x01 :bank-byte 0x10 :fixed-byte 0x11}
        set-addr (fn [a] [[:lda [:imm (bit-shift-right a 8)]] [:sta :addr]
                          [:lda [:imm (bit-and a 0xFF)]] [:sta :addr]])
        ;; tile `tile` down a column, from the second row (the PPU steps by 32)
        column (fn [label at tile]
                 [(set-addr (+ at 32)) [:lda [:imm tile]] [:ldx [:imm 29]]
                  [:label label] [:sta :data] [:dex] [:bne label]])
        ;; a blank top row, 29 rows of tiles 0-127 XOR `flip`, attributes
        fill (fn [label at flip]
               (let [l #(keyword (str (name label) "-" %))]
                 [[:lda [:imm 0]] [:sta :ctrl]
                  (set-addr at)
                  [:lda [:imm 0]] [:ldx [:imm 32]]
                  [:label (l "top")] [:sta :data] [:dex] [:bne (l "top")]
                  [:ldy [:imm 3]]
                  [:label (l "page")] [:ldx [:imm 0]]
                  [:label (l "tile")] [:txa] [:and [:imm 0x7F]] [:eor [:imm flip]] [:sta :data] [:inx] [:bne (l "tile")]
                  [:dey] [:bne (l "page")]
                  [:label (l "end")] [:txa] [:and [:imm 0x7F]] [:eor [:imm flip]] [:sta :data] [:inx] [:cpx [:imm 224]] [:bne (l "end")]
                  [:lda [:imm 4]] [:sta :ctrl]
                  (column (l "fd") (+ at 8) 0xFD)
                  (column (l "fe") (+ at 20) 0xFE)]))
        program [[:label :reset]
                 [:sei] [:cld] [:ldx [:imm 0xFF]] [:txs]
                 [:lda [:imm 0]] [:sta :frames]
                 [:bit :status]
                 [:label :vblank-1] [:bit :status] [:bpl :vblank-1]
                 [:label :vblank-2] [:bit :status] [:bpl :vblank-2]
                 (set-addr 0x3F00)
                 [:ldx [:imm 0]]
                 [:label :palette] [:lda :colours :x] [:sta :data] [:inx] [:cpx [:imm 32]] [:bne :palette]
                 ;; every register, as a game would: at power on, jsnes shows
                 ;; tile bank 1 at $1000 though its registers say 0
                 [:lda [:imm 0]] [:sta 0xD000] [:sta 0xE000]
                 [:sta 0xF000]                            ; vertical: two nametables
                 (fill :screen-0 0x2000 0x2A)
                 (fill :screen-1 0x2400 0)
                 [:label :vblank-3] [:bit :status] [:bpl :vblank-3]
                 [:lda [:imm 0]] [:sta :scroll] [:sta :scroll]
                 [:lda [:imm 0x91]] [:sta :ctrl]          ; NMI on, tiles at $1000, nametable $2400
                 [:lda [:imm 0x0A]] [:sta :mask]          ; background on
                 [:label :forever] [:jmp :forever]
                 [:label :nmi]
                 [:inc :frames]
                 [:lda :frames] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:and [:imm 7]] [:sta :k]
                 [:tax]
                 [:lda :prg-banks :x] [:sta 0xA000]
                 [:lda :fd-banks :x] [:sta 0xD000]
                 [:lda :fe-banks :x] [:sta 0xE000]
                 [:lda :mirrors :x] [:sta 0xF000]
                 [:lda 0x8000] [:sta :bank-byte]
                 [:lda 0xA000] [:sta :fixed-byte]
                 [:rti]
                 [:label :prg-banks] [:db 0 3 6 9 12 15 1 2]
                 [:label :fd-banks] [:db 0 1 1 2 3 7 6 0]
                 [:label :fe-banks] [:db 1 1 2 2 4 5 0 0]
                 [:label :mirrors] [:db 0 0 0 1 1 0 0 1]
                 [:label :colours] [:db (repeat 2 [0x0F 0x16 0x2A 0x12 0x0F 0x27 0x1A 0x02
                                                   0x0F 0x30 0x21 0x14 0x0F 0x19 0x28 0x06])]
                 [:org 0xFFFA] [:dw :nmi :reset :nmi]]
        code (:bytes (asm/assemble program {:org 0xE000 :symbols syms}))]
    (assert (= 0x2000 (count code)))
    (js/Uint8Array.from
     (clj->js (concat [0x4E 0x45 0x53 0x1A 8 4 0x90 0 0 0 0 0 0 0 0 0]
                      (mapcat #(repeat 0x2000 %) (range 15)) code
                      (made-up-tiles 4))))))

(deftest mmc2
  ;; Mapper 9 (MMC2): the tiles switch twice in every line, as tiles $FD and
  ;; $FE are fetched. Compared with jsnes every frame (RAM and picture)
  ;; through all eight steps.
  (let [p (pair (mmc2-test-rom))
        seen (atom {})                          ; k -> [the banks' numbers, the picture]
        columns (fn [picture from to]           ; the pixels of tile columns `from` to `to`
                  (for [y (range 8 240), x (range (* 8 from) (* 8 (inc to)))] (nth picture (+ x (* 256 y)))))]
    (is (nil? (play! p 8)) "the first 8 frames")
    (dotimes [i 9]
      (is (nil? (play! p 16)) (str "16 more frames, " (inc i) " switches in"))
      (swap! seen assoc (emu/cpu-peek (:emu (:ours p)) 0x01)
             [(emu/cpu-peek (:emu (:ours p)) 0x10) (emu/cpu-peek (:emu (:ours p)) 0x11)
              (vec @(:pic (:ours p)))]))
    (is (= (set (range 8)) (set (keys @seen))) "it went through all eight steps")
    ;; (bank 15 is the program itself, which starts with SEI: $78)
    (is (= [0 3 6 9 12 0x78 1 2] (map #(first (@seen %)) (range 8))) "the right bank at $8000 each time")
    (is (= #{13} (set (map #(second (@seen %)) (range 8)))) "and $A000 stays put")
    (let [pic #(nth (@seen %) 2)]
      (is (= 8 (count (set (map pic (range 8))))) "and each looked different")
      ;; from step 0 to 1 only the $FD bank changes; from 1 to 2 only the $FE one
      (is (= (columns (pic 0) 0 8) (columns (pic 1) 0 8)) "left of the switch, and tile $FD itself")
      (is (not= (columns (pic 0) 9 20) (columns (pic 1) 9 20)))
      (is (= (columns (pic 0) 21 31) (columns (pic 1) 21 31)))
      (is (not= (columns (pic 1) 0 8) (columns (pic 2) 0 8)))
      (is (= (columns (pic 1) 9 20) (columns (pic 2) 9 20)) "up to tile $FE itself")
      (is (not= (columns (pic 1) 21 31) (columns (pic 2) 21 31))))
    (testing "looking at the tiles from the page doesn't change the picture"
      (emu/ppu-memory (:emu (:ours p)))
      (is (nil? (play! p 4))))))

(deftest sound
  (testing "a game's sound comes out, at the rate asked for"
    (let [heard #js []
          e (machine/create {:on-frame (fn [_])})]
      (emu/set-audio-sink! e (fn [left _] (.push heard left)))
      (emu/load-rom! e (sample/rom "hopper"))
      (dotimes [_ 60] (emu/frame! e))
      (is (< 47700 (.-length heard) 48100) "about a second of it")
      (emu/button-down! e 1 :start)
      (dotimes [_ 5] (emu/frame! e))
      (emu/button-up! e 1 :start)
      (emu/button-down! e 1 :a)
      (set! (.-length heard) 0)
      (dotimes [_ 60] (emu/frame! e))
      (is (every? #(<= 0 % 1) heard))
      (is (< 0.05 (- (apply max heard) (apply min heard))) "and it isn't silence"))))

(deftest a-console-by-itself
  (testing "with just a cartridge, as the toolkit's live tools make one"
    (let [m (console/create (sample/rom "hello"))
          samples (atom 0)]
      (console/set-sink! m (fn [_ _] (swap! samples inc)))
      (dotimes [_ 10] (is (nil? (console/frame! m))))
      (is (< 7800 @samples 8100) "48,000 samples a second"))))
