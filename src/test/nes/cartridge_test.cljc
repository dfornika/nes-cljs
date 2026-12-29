(ns nes.cartridge-test
  (:require [clojure.test :refer [deftest is testing]]
            [nes.bytes :as bytes]
            [nes.cartridge :as cart]
            [nes.ppu.memory :as memory]))

(defn- ines
  "An iNES file: `prg-banks` of 16 KB (each filled with its bank number,
  then the address's low byte at the end), `chr-banks` of 8 KB (filled
  with $C0, $C1, ...: $C0 + the bank number), with these flags 6 (whose top 4 bits are the mapper number's
  low 4), and flags 7 if given (its high 4)."
  [prg-banks chr-banks flags6 & [flags7]]
  (bytes/from (concat [0x4E 0x45 0x53 0x1A prg-banks chr-banks flags6 (or flags7 0) 0 0 0 0 0 0 0 0]
                      (for [b (range prg-banks), i (range 0x4000)] (if (< i 0x3FF0) b (bit-and i 0xFF)))
                      (for [b (range chr-banks), _ (range 0x2000)] (+ 0xC0 b)))))

(deftest nrom
  (testing "16 KB of program, seen at $8000 and again at $C000"
    (let [c (cart/load (ines 1 1 0))]
      (is (= [0 0 0xFC] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000) (cart/cpu-read c 0xFFFC)]))))
  (testing "32 KB: two banks"
    (let [c (cart/load (ines 2 1 0))]
      (is (= [0 1] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))))
  (testing "program ROM can't be written; the RAM at $6000 can"
    (let [c (cart/load (ines 1 1 0))]
      (cart/cpu-write! c 0x8000 0x55)
      (cart/cpu-write! c 0x6000 0x55)
      (is (= [0 0x55] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0x6000)]))
      (is (nil? (cart/cpu-read c 0x5000)) "nothing answers at $5000")))
  (testing "tiles: ROM, or RAM if there's no CHR ROM"
    (let [rom (cart/load (ines 1 1 0))
          ram (cart/load (ines 1 0 0))]
      (memory/video-write! rom 0x10 1)
      (memory/video-write! ram 0x10 1)
      (is (= [0xC0 1] [(memory/video-read rom 0x10) (memory/video-read ram 0x10)]))))
  (testing "mirroring from the header"
    (let [vertical (cart/load (ines 1 1 1))]
      (memory/video-write! vertical 0x2005 7)
      (is (= [7 0] [(memory/video-read vertical 0x2805) (memory/video-read vertical 0x2405)])))))

(deftest uxrom
  (let [c (cart/load (ines 4 0 0x20))]            ; mapper 2: 64 KB of program, CHR RAM
    (testing "at power on: bank 0 at $8000, the last bank at $C000"
      (is (= [0 3] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)])))
    (testing "writing a bank number anywhere from $8000 switches $8000-$BFFF"
      (cart/cpu-write! c 0x8000 2)
      (is (= [2 2] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xBFEF)]))
      (cart/cpu-write! c 0xFFFF 1)
      (is (= 1 (cart/cpu-read c 0x9000))))
    (testing "and $C000-$FFFF never moves: the vectors are always there"
      (doseq [b (range 4)]
        (cart/cpu-write! c 0x8000 b)
        (is (= 3 (cart/cpu-read c 0xC000)))
        (is (= 0xFC (cart/cpu-read c 0xFFFC)))))
    (testing "a bank number past the end wraps round"
      (cart/cpu-write! c 0x8000 5)
      (is (= 1 (cart/cpu-read c 0x8000))))
    (testing "the ROM itself isn't changed by those writes"
      (is (= 3 (bytes/at (cart/prg c) 0xC000))))
    (testing "the tiles are RAM"
      (memory/video-write! c 0x10 7)
      (is (= 7 (memory/video-read c 0x10))))))

(deftest cnrom
  (let [c (cart/load (ines 2 4 0x30))]            ; mapper 3: 32 KB of program, four 8 KB tile banks
    (testing "at power on, the PPU sees tile bank 0"
      (is (= [0xC0 0xC0] [(memory/video-read c 0x0000) (memory/video-read c 0x1FFF)])))
    (testing "writing a bank number anywhere from $8000 switches all 8 KB of tiles"
      (cart/cpu-write! c 0x8000 2)
      (is (= [0xC2 0xC2] [(memory/video-read c 0x0000) (memory/video-read c 0x1FFF)]))
      (cart/cpu-write! c 0xFFFF 3)
      (is (= 0xC3 (memory/video-read c 0x1000))))
    (testing "the program doesn't move"
      (doseq [b (range 4)]
        (cart/cpu-write! c 0x8000 b)
        (is (= [0 1 0xFC] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000) (cart/cpu-read c 0xFFFC)]))))
    (testing "a bank number past the end wraps round"
      (cart/cpu-write! c 0x8000 5)
      (is (= 0xC1 (memory/video-read c 0x0010))))
    (testing "the tiles are ROM"
      (memory/video-write! c 0x0010 7)
      (is (= 0xC1 (memory/video-read c 0x0010))))
    (testing "and the nametables are RAM, as on NROM"
      (memory/video-write! c 0x2005 9)
      (is (= 9 (memory/video-read c 0x2005))))))

(deftest axrom
  (let [c (cart/load (ines 8 0 0x71))]            ; mapper 7: 128 KB of program, CHR RAM
    (testing "at power on: the first 32 KB, and the first screen, whatever the header says"
      (is (= [0 1] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))
      (is (= :single-screen (cart/current-mirroring c :vertical))))
    (testing "writing a bank number anywhere from $8000 switches all 32 KB, vectors too"
      (cart/cpu-write! c 0x8000 2)
      (is (= [4 5] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))
      (is (= [0x10000 0x17FFF] [(cart/prg-offset c 0x8000) (cart/prg-offset c 0xFFFF)]))
      (cart/cpu-write! c 0xFFFF 3)
      (is (= [6 7] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)])))
    (testing "a bank number past the end wraps round"
      (cart/cpu-write! c 0x8000 5)
      (is (= [2 3] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)])))
    (testing "all four nametables show one screen; bit 4 picks which"
      (cart/cpu-write! c 0x8000 0)
      (memory/video-write! c 0x2005 7)
      (cart/cpu-write! c 0x8000 0x10)
      (is (= :single-screen-b (cart/current-mirroring c :vertical)))
      (is (= 0 (cart/cpu-read c 0x8000)) "and isn't part of the bank number")
      (memory/video-write! c 0x2C05 9)
      (is (= [9 9 9 9] (map #(memory/video-read c %) [0x2005 0x2405 0x2805 0x2C05])))
      (cart/cpu-write! c 0x8000 0)
      (is (= [7 7 7 7] (map #(memory/video-read c %) [0x2005 0x2405 0x2805 0x2C05]))))
    (testing "the tiles are RAM"
      (memory/video-write! c 0x10 7)
      (is (= 7 (memory/video-read c 0x10))))))

;; (`ines` numbers the 16 KB halves of each 32 KB bank: bank n holds 2n, 2n+1)
(deftest gxrom
  (let [c (cart/load (ines 8 4 0x21 0x40))]       ; mapper 66: 128 KB of program, 32 KB of tiles
    (testing "at power on: the first 32 KB, and the first 8 KB of tiles"
      (is (= [0 1 0xC0] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000) (memory/video-read c 0)])))
    (testing "bits 4-5 of a write anywhere from $8000 switch all 32 KB of program"
      (cart/cpu-write! c 0x8000 0x20)
      (is (= [4 5 0xC0] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000) (memory/video-read c 0)]))
      (is (= [0x10000 0x17FFF] [(cart/prg-offset c 0x8000) (cart/prg-offset c 0xFFFF)])))
    (testing "bits 0-1 switch all 8 KB of tiles"
      (cart/cpu-write! c 0xFFFF 0x02)
      (is (= [0 1] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))
      (is (= [0xC2 0xC2] [(memory/video-read c 0) (memory/video-read c 0x1FFF)])))
    (testing "both at once, and the other bits mean nothing"
      (cart/cpu-write! c 0x8000 0xFD)              ; 11 11 11 01
      (is (= [6 7 0xC1] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000) (memory/video-read c 0)])))
    (testing "the tiles are ROM"
      (memory/video-write! c 0x10 7)
      (is (= 0xC1 (memory/video-read c 0x10))))
    (testing "the nametables are RAM, mirrored as the header says"
      (memory/video-write! c 0x2005 9)
      (is (= [9 9 0] (map #(memory/video-read c %) [0x2005 0x2805 0x2405]))))
    (testing "the RAM at $6000 isn't the register"
      (cart/cpu-write! c 0x6000 0x55)
      (is (= [0x55 6] [(cart/cpu-read c 0x6000) (cart/cpu-read c 0x8000)]))))
  (testing "bank numbers past the end wrap round"
    (let [c (cart/load (ines 4 2 0x20 0x40))]
      (cart/cpu-write! c 0x8000 0x33)
      (is (= [2 3 0xC1] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000) (memory/video-read c 0)])))))

(deftest other-mappers
  (is (thrown-with-msg? #?(:clj Exception :cljs js/Error) #"Mapper 5 \(MMC5\).*only mappers 0, 1, 2, 3, 4, 7, 9 and 66"
                        (cart/load (bytes/from (concat [0x4E 0x45 0x53 0x1A 1 1 0x50 0 0 0 0 0 0 0 0 0]
                                                       (repeat (+ 0x4000 0x2000) 0)))))))

(defn- mmc1-write!
  "Load `value` into the MMC1 register at `addr` the way a game does: five
  writes, one bit each, lowest first."
  [c addr value]
  (doseq [i (range 5)]
    (cart/cpu-write! c addr (bit-and (bit-shift-right value i) 1))))

(defn- mmc1
  "An MMC1 cartridge with 16 x 16 KB of program and 128 KB of tiles, each
  4 KB of tiles filled with its own number (for telling them apart)."
  []
  (let [c (cart/load (ines 16 16 0x10))]
    (doseq [i (range 0x20000)] (bytes/put! (cart/chr c) i (quot i 0x1000)))
    c))

(deftest mmc1-test
  (testing "at power on: bank 0 at $8000, the last at $C000, tiles 0 and 1, header's mirroring"
    (let [c (mmc1)]
      (is (= [0 15 0 1 :horizontal]
             [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)
              (memory/video-read c 0) (memory/video-read c 0x1000)
              (cart/current-mirroring c :vertical)]))))
  (testing "a register only changes on the fifth write"
    (let [c (mmc1)]
      (doseq [_ (range 4)] (cart/cpu-write! c 0xE000 1))
      (is (= 0 (cart/cpu-read c 0x8000)))
      (cart/cpu-write! c 0xE000 0)
      (is (= 15 (cart/cpu-read c 0x8000)) "0b01111 = 15")))
  (testing "a write with bit 7 set starts over"
    (let [c (mmc1)]
      (cart/cpu-write! c 0xE000 1)
      (cart/cpu-write! c 0xE000 1)
      (cart/cpu-write! c 0x8000 0x80)
      (mmc1-write! c 0xE000 3)
      (is (= 3 (cart/cpu-read c 0x8000)))))
  (testing "program mode 3: switch $8000, last bank fixed at $C000"
    (let [c (mmc1)]
      (mmc1-write! c 0xE000 5)
      (is (= [5 15 0xFC] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000) (cart/cpu-read c 0xFFFC)]))))
  (testing "program mode 2: first bank fixed at $8000, switch $C000"
    (let [c (mmc1)]
      (mmc1-write! c 0x8000 0x08)
      (mmc1-write! c 0xE000 5)
      (is (= [0 5] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))))
  (testing "32 KB mode: the bank's lowest bit is ignored"
    (let [c (mmc1)]
      (mmc1-write! c 0x8000 0x00)
      (mmc1-write! c 0xE000 5)
      (is (= [4 5] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))))
  (testing "a mode change applies straight away, and bit 7 sets mode 3"
    (let [c (mmc1)]
      (mmc1-write! c 0xE000 5)
      (mmc1-write! c 0x8000 0x08)
      (is (= [0 5] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))
      (cart/cpu-write! c 0x8000 0x80)
      (is (= [5 15] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))))
  (testing "8 KB tiles: the bank's lowest bit is ignored"
    (let [c (mmc1)]
      (mmc1-write! c 0xA000 7)
      (mmc1-write! c 0xC000 20)
      (is (= [6 7] [(memory/video-read c 0x0010) (memory/video-read c 0x1010)]))))
  (testing "4 KB tiles: two banks"
    (let [c (mmc1)]
      (mmc1-write! c 0x8000 0x1C)
      (mmc1-write! c 0xA000 7)
      (mmc1-write! c 0xC000 20)
      (is (= [7 20] [(memory/video-read c 0x0010) (memory/video-read c 0x1010)]))))
  (testing "tile ROM can't be written"
    (let [c (mmc1)]
      (memory/video-write! c 0x10 0x55)
      (is (= 0 (memory/video-read c 0x10)))))
  (testing "mirroring, set by the game"
    (let [c (mmc1)]
      (doseq [[bits expected] [[0 :single-screen] [1 :single-screen-b] [2 :vertical] [3 :horizontal]]]
        (mmc1-write! c 0x8000 (bit-or 0x0C bits))
        (is (= expected (cart/current-mirroring c :horizontal)))))
    (let [c (mmc1)]
      (mmc1-write! c 0x8000 0x0E)                 ; vertical
      (memory/video-write! c 0x2005 7)
      (is (= [7 0] [(memory/video-read c 0x2805) (memory/video-read c 0x2405)]))
      (mmc1-write! c 0x8000 0x0D)                 ; the second 1 KB everywhere
      (is (= [0 0 0 0] (mapv #(memory/video-read c (+ % 5)) [0x2000 0x2400 0x2800 0x2C00])))
      (mmc1-write! c 0x8000 0x0C)                 ; the first 1 KB everywhere
      (is (= [7 7 7 7] (mapv #(memory/video-read c (+ % 5)) [0x2000 0x2400 0x2800 0x2C00])))))
  (testing "CHR RAM: 8 KB, written through the banks"
    (let [c (cart/load (ines 8 0 0x10))]
      (mmc1-write! c 0x8000 0x1C)                 ; 4 KB mode
      (mmc1-write! c 0xA000 1)                    ; the second 4 KB at $0000,
      (mmc1-write! c 0xC000 1)                    ; and at $1000
      (memory/video-write! c 0x1010 9)
      (is (= [9 9] [(memory/video-read c 0x0010) (memory/video-read c 0x1010)]))))
  (testing "512 KB of program: bit 4 of the tile bank at $0000 picks the 256 KB half"
    (let [c (cart/load (ines 32 0 0x10))]
      (is (= [0 15] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))
      (mmc1-write! c 0xA000 0x10)
      (mmc1-write! c 0xE000 2)
      (is (= [18 31] [(cart/cpu-read c 0x8000) (cart/cpu-read c 0xC000)]))))
  (testing "the RAM at $6000"
    (let [c (mmc1)]
      (cart/cpu-write! c 0x6000 0x55)
      (is (= 0x55 (cart/cpu-read c 0x6000))))))

(defn- mmc3
  "An MMC3 cartridge with 8 x 16 KB of program (16 banks of 8 KB) and 64 KB
  of tiles, each 1 KB of tiles filled with its own number."
  []
  (let [c (cart/load (ines 8 8 0x40))]
    (doseq [i (range 0x10000)] (bytes/put! (cart/chr c) i (quot i 0x400)))
    c))

(defn- bank!
  "Put `value` in MMC3 bank register `r`, with the rest of the bank select byte `mode`."
  [c mode r value]
  (cart/cpu-write! c 0x8000 (bit-or mode r))
  (cart/cpu-write! c 0x8001 value))

(defn- prg-at
  "Which 16 KB bank (as `ines` fills it) is behind each of $8000 $A000 $C000 $E000,
  as 8 KB bank numbers."
  [c]
  ;; `ines` fills each 16 KB with its number, so an 8 KB bank n holds n/2:
  ;; read the low byte of the address too, to tell the halves apart
  (mapv #(cart/cpu-read c %) [0x8000 0xA000 0xC000 0xE000]))

(defn- clock!
  "Make A12 go low, then high, long after (no clock connected: every rise counts)."
  [c]
  (memory/address! c 0x0000)
  (memory/address! c 0x1000))

(deftest mmc3-test
  (testing "at power on: banks 0 and 1, then the last two"
    (is (= [0 0 7 7] (prg-at (mmc3)))))
  (testing "program mode 0: R6 at $8000, R7 at $A000, the second last at $C000"
    (let [c (mmc3)]
      (bank! c 0 6 4)                           ; 8 KB bank 4: the first half of 16 KB bank 2
      (bank! c 0 7 11)                          ; 8 KB bank 11: the second half of bank 5
      (is (= [2 5 7 7] (prg-at c)))
      (is (= 0xFC (cart/cpu-read c 0xFFFC)) "the reset vector's bytes, in the last bank")))
  (testing "program mode 1: R6 at $C000, the second last at $8000"
    (let [c (mmc3)]
      (bank! c 0x40 6 4)
      (is (= [7 0 2 7] (prg-at c)))))
  (testing "tiles: R0 and R1 are 2 KB each (lowest bit ignored), R2-R5 1 KB"
    (let [c (mmc3)]
      (doseq [[r v] [[0 9] [1 20] [2 40] [3 41] [4 42] [5 63]]] (bank! c 0 r v))
      (is (= [8 9 20 21 40 41 42 63]
             (mapv #(memory/video-read c (* % 0x400)) (range 8))))
      (testing "and mode C swaps the halves"
        (cart/cpu-write! c 0x8000 0x80)
        (is (= [40 41 42 63 8 9 20 21]
               (mapv #(memory/video-read c (* % 0x400)) (range 8)))))))
  (testing "mirroring, set by the game"
    (let [c (mmc3)]
      (cart/cpu-write! c 0xA000 0)
      (is (= :vertical (cart/current-mirroring c :horizontal)))
      (cart/cpu-write! c 0xA000 1)
      (is (= :horizontal (cart/current-mirroring c :vertical)))
      (memory/video-write! c 0x2005 7)
      (is (= [7 7 0] [(memory/video-read c 0x2005) (memory/video-read c 0x2405) (memory/video-read c 0x2805)]))))
  (testing "the line counter"
    (let [c (mmc3)
          irq? #(>= (cart/irq-since c) 0)]
      (cart/cpu-write! c 0xC000 2)              ; reload value 2
      (cart/cpu-write! c 0xC001 0)              ; reload at the next count
      (cart/cpu-write! c 0xE001 0)              ; interrupts on
      (clock! c)                                ; 2
      (is (not (irq?)))
      (clock! c)                                ; 1
      (is (not (irq?)))
      (memory/address! c 0x1000)                ; no change: no count
      (memory/address! c 0x1FFF)
      (clock! c)                                ; 0: interrupt
      (is (irq?))
      (cart/cpu-write! c 0xE000 0)              ; off, and let go
      (is (not (irq?)))
      (cart/cpu-write! c 0xE001 0)
      (clock! c)                                ; reloaded: 2
      (clock! c)
      (clock! c)                                ; 0 again
      (is (irq?))))
  (testing "a rise too soon after A12 went low doesn't count"
    (let [c (mmc3)
          now (atom 0)]
      (cart/connect-clock! c #(deref now))
      (cart/cpu-write! c 0xC000 0)
      (cart/cpu-write! c 0xE001 0)
      (memory/address! c 0x0000)
      (swap! now + 4)
      (memory/address! c 0x1000)
      (is (neg? (cart/irq-since c)) "low for 4 dots: ignored")
      (memory/address! c 0x0000)
      (swap! now + 10)
      (memory/address! c 0x1000)
      (is (= 14 (cart/irq-since c)) "low for 10: counted (and 0 means an interrupt)")))
  (testing "four screens: the header's, whatever $A000 says"
    (let [c (cart/load (ines 8 8 0x48))]
      (cart/cpu-write! c 0xA000 1)
      (is (= :four-screen (cart/current-mirroring c :horizontal)))))
  (testing "the RAM at $6000"
    (let [c (mmc3)]
      (cart/cpu-write! c 0x7FFF 0x55)
      (is (= 0x55 (cart/cpu-read c 0x7FFF))))))

(defn- mmc2
  "An MMC2 cartridge with 8 x 16 KB of program (16 banks of 8 KB) and 128 KB
  of tiles, each 4 KB of tiles filled with its own number."
  []
  (let [c (cart/load (ines 8 16 0x90))]
    (doseq [i (range 0x20000)] (bytes/put! (cart/chr c) i (quot i 0x1000)))
    c))

(defn- tiles-at
  "Which 4 KB tile banks the PPU sees at $0000 and $1000."
  [c]
  [(memory/video-read c 0) (memory/video-read c 0x1000)])

(deftest mmc2-test
  (testing "at power on: bank 0 at $8000, then the last three"
    (is (= [0 6 7 7] (prg-at (mmc2))))
    (is (= [0x1A000 0x1FFFF] (let [c (mmc2)] [(cart/prg-offset c 0xA000) (cart/prg-offset c 0xFFFF)]))))
  (testing "$A000 switches 8 KB of program at $8000, and nothing else moves"
    (let [c (mmc2)]
      (cart/cpu-write! c 0xA000 5)
      (is (= 0xA000 (cart/prg-offset c 0x8000)))
      (cart/cpu-write! c 0xAFFF 0xF4)             ; (only the low 4 bits count)
      (is (= [2 6 7 7] (prg-at c)))
      (is (= 0xFC (cart/cpu-read c 0xFFFC)) "the reset vector's bytes, in the last bank")))
  (testing "$8000-$9FFF isn't a register"
    (let [c (mmc2), before (cart/mapper-state c)]
      (cart/cpu-write! c 0x8000 0xFF)
      (cart/cpu-write! c 0x9FFF 0xFF)
      (is (= before (cart/mapper-state c)))))
  (testing "tiles: two banks for each half, and what the PPU reads picks which"
    (let [c (mmc2)]
      (doseq [[addr bank] [[0xB000 3] [0xC000 4] [0xD000 5] [0xE000 6]]] (cart/cpu-write! c addr bank))
      (is (= [4 6] (tiles-at c)) "the $FE banks, at power on")
      (is (= 4 (memory/video-read c 0x0FD8)) "tile $FD itself comes from the old bank")
      (is (= [3 6] (tiles-at c)) "and then the first half has switched")
      (is (= 6 (memory/video-read c 0x1FD8)))
      (is (= [3 5] (tiles-at c)))
      (is (= 3 (memory/video-read c 0x0FE8)))
      (is (= [4 5] (tiles-at c)))
      (is (= 5 (memory/video-read c 0x1FE8)))
      (is (= [4 6] (tiles-at c)))
      (testing "a new number for the bank in use shows straight away"
        (cart/cpu-write! c 0xC000 9)
        (cart/cpu-write! c 0xD000 10)
        (is (= [9 6] (tiles-at c))))))
  (testing "which reads turn a latch"
    (let [turned (fn [latch from]
                   (vec (for [addr (concat (range 0x0FC0 0x1000) (range 0x1FC0 0x2000))
                              :let [c (mmc2)]
                              :when (do (cart/set-mapper-state! c (assoc (cart/mapper-state c) :latch0 from :latch1 from))
                                        (memory/video-read c addr)
                                        (not= from (latch (cart/mapper-state c))))]
                          addr)))]
      (is (= [0x0FD8] (turned :latch0 0xFE)) "at $0000 only the top row of the tile")
      (is (= [0x0FE8] (turned :latch0 0xFD)))
      (is (= (range 0x1FD8 0x1FE0) (turned :latch1 0xFE)) "at $1000 any row")
      (is (= (range 0x1FE8 0x1FF0) (turned :latch1 0xFD)))))
  (testing "looking from outside doesn't turn one"
    (let [c (mmc2), before (cart/mapper-state c)]
      (cart/cpu-write! c 0xD000 5)
      (dotimes [addr 0x3F00] (memory/look c addr))
      (is (= (assoc before :fd1 5) (cart/mapper-state c)))))
  (testing "a bank number past the end wraps round"
    (let [c (cart/load (ines 2 2 0x90))]
      (cart/cpu-write! c 0xA000 6)
      (cart/cpu-write! c 0xC000 6)
      (is (= [0x4000 0xC1] [(cart/prg-offset c 0x8000) (memory/video-read c 0)]))))
  (testing "tile ROM can't be written"
    (let [c (mmc2)]
      (memory/video-write! c 0x10 0x55)
      (is (= 0 (memory/video-read c 0x10)))))
  (testing "mirroring: the header's until the game sets it"
    (let [c (mmc2)]
      (is (= :horizontal (cart/current-mirroring c :vertical)))
      (cart/cpu-write! c 0xF000 0)
      (is (= :vertical (cart/current-mirroring c :horizontal)))
      (memory/video-write! c 0x2005 7)
      (is (= [7 7 0] (map #(memory/video-read c %) [0x2005 0x2805 0x2405])))
      (cart/cpu-write! c 0xFFFF 1)
      (is (= [7 7 0] (map #(memory/video-read c %) [0x2005 0x2405 0x2805])))))
  (testing "the RAM at $6000"
    (let [c (mmc2)]
      (cart/cpu-write! c 0x7FFF 0x55)
      (is (= 0x55 (cart/cpu-read c 0x7FFF))))))
