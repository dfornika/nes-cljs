(ns nes.cartridge
  "Cartridges: what's on the circuit board, and how the console reaches it.

  A cartridge connects to both of the console's buses. The CPU sees its
  program ROM at $8000-$FFFF (and sometimes RAM at $6000-$7FFF); the PPU
  sees its tiles at $0000-$1FFF, and the cartridge also decides how the
  console's 2 KB of nametable RAM fills the PPU's four nametables
  (mirroring, see nes.ppu.memory).

  Simple cartridges are wired straight through. Bigger ones have a
  'mapper' chip that switches which part of a large ROM appears where;
  each kind of mapper has a number in the iNES header. This namespace has
  mapper 0 (NROM, the simplest: no switching), which is what every game
  made with cartridj is so far, mapper 1 (MMC1: switches everything,
  mirroring included), mapper 2 (UxROM: one switchable bank of
  program ROM), mapper 3 (CNROM: switchable tiles), mapper 4 (MMC3:
  finer switching, and an interrupt partway down the picture), mapper 7
  (AxROM: all of the program at once, and one screen of background or the
  other), mapper 9 (MMC2: tiles that switch as the picture is drawn) and
  mapper 66 (GxROM: all of the program and all of the tiles).

  See https://www.nesdev.org/wiki/Mapper"
  (:refer-clojure :exclude [load])
  (:require [nes.bytes :as bytes]
            [nes.ppu.memory :as memory]
            [nes.rom :as rom]))

(defprotocol Cartridge
  (cpu-read [cart addr] "The byte the CPU reads at `addr` ($4020-$FFFF), or nil if nothing answers.")
  (cpu-write! [cart addr value] "The CPU writes `value` to `addr` ($4020-$FFFF).")
  (prg-offset [cart addr]
    "Where in the program ROM the byte at `addr` ($8000-$FFFF) is, with the
    banks as they are now.")
  (prg [cart] "The program ROM, as a byte array (for changing it from outside).")
  (chr [cart] "The tile ROM or RAM, as a byte array."))

(defprotocol Saved
  "What a save state has to keep of a cartridge (see nes.save-state): what
  the game can change. Not the ROM."
  (writable [cart]
    "The memories a game can write, by name: the arrays themselves, not
    copies. :prg-ram, :nametables, :chr-ram if the tiles are in RAM, and
    :banks if the mapper keeps its bank numbers in an array.")
  (mapper-state [cart] "The rest of the mapper chip's registers, as a map.")
  (set-mapper-state! [cart state] "Set them from a map `mapper-state` gave.")
  (twin [cart]
    "A copy that shares nothing with `cart` a game or anyone else can
    change, ROM included. (A clock isn't copied: see `Clocked`.)"))

;; Mapper 0. Program ROM is 16 KB (appearing twice, at $8000 and $C000) or
;; 32 KB. Tiles are 8 KB of ROM, or of RAM if the header says there's no
;; CHR ROM. Some boards have 8 KB of RAM at $6000, so it's here too.
(deftype Nrom [prg-rom prg-ram chr-mem video]
  Cartridge
  (cpu-read [this addr]
    (cond
      (>= addr 0x8000) (bytes/at prg-rom (prg-offset this addr))
      (>= addr 0x6000) (bytes/at prg-ram (- addr 0x6000))
      :else nil))
  (prg-offset [_ addr] (bit-and (- addr 0x8000) (dec (bytes/size prg-rom))))
  (cpu-write! [_ addr value]
    (when (<= 0x6000 addr 0x7FFF) (bytes/put! prg-ram (- addr 0x6000) value)))
  (prg [_] prg-rom)
  (chr [_] chr-mem)
  Saved
  (writable [_] (assoc (memory/writable video) :prg-ram prg-ram))
  (mapper-state [_] {})
  (set-mapper-state! [_ _] nil)
  (twin [_]
    (let [chr (bytes/copy chr-mem)]
      (Nrom. (bytes/copy prg-rom) (bytes/copy prg-ram) chr (memory/twin video chr))))
  memory/VideoMemory
  (video-read [_ addr] (memory/video-read video addr))
  (video-write! [_ addr value] (memory/video-write! video addr value)))

;; Mapper 2. Program ROM is up to 256 KB (sometimes more), in 16 KB banks.
;; $C000-$FFFF always shows the last bank: that's where the reset code and
;; the interrupt vectors are, so they're there whatever is switched in.
;; $8000-$BFFF shows the bank the game picks, by writing its number
;; anywhere from $8000 up. ROM can't be written, so the mapper chip
;; listens for those writes instead. Tiles are 8 KB of RAM, which the game
;; fills itself.
;;
;; (On some UxROM boards the ROM answers the write too, and the chip sees
;; the value ANDed with the ROM's byte there: a 'bus conflict'. Games
;; avoid trouble by writing to a byte that already holds the number. jsnes
;; leaves bus conflicts out, so this does too.)
(deftype Uxrom [prg-rom prg-ram chr-mem video ^:mutable ^:unsynchronized-mutable bank]
  Cartridge
  (cpu-read [this addr]
    (cond
      (>= addr 0x8000) (bytes/at prg-rom (prg-offset this addr))
      (>= addr 0x6000) (bytes/at prg-ram (- addr 0x6000))
      :else nil))
  (prg-offset [_ addr]
    (let [banks (quot (bytes/size prg-rom) 0x4000)]
      (if (>= addr 0xC000)
        (+ (* (dec banks) 0x4000) (- addr 0xC000))
        (+ (* (mod bank banks) 0x4000) (- addr 0x8000)))))
  (cpu-write! [_ addr value]
    (cond
      (>= addr 0x8000) (set! bank value)
      (>= addr 0x6000) (bytes/put! prg-ram (- addr 0x6000) value)))
  (prg [_] prg-rom)
  (chr [_] chr-mem)
  Saved
  (writable [_] (assoc (memory/writable video) :prg-ram prg-ram))
  (mapper-state [_] {:prg-bank bank})
  (set-mapper-state! [_ m] (set! bank (:prg-bank m)))
  (twin [_]
    (let [chr (bytes/copy chr-mem)]
      (Uxrom. (bytes/copy prg-rom) (bytes/copy prg-ram) chr (memory/twin video chr) bank)))
  memory/VideoMemory
  (video-read [_ addr] (memory/video-read video addr))
  (video-write! [_ addr value] (memory/video-write! video addr value)))

;; Mapper 3. The opposite of UxROM: program ROM is fixed (16 or 32 KB, as
;; on NROM), and the tiles switch. Tile ROM is up to 32 KB (sometimes
;; more), in 8 KB banks, and the PPU sees the one the game picks, by
;; writing its number anywhere from $8000 up. A game can switch in a whole
;; new set of tiles at once, to animate the background, say, or for a new
;; screen. The nametables are as on NROM, so they're left to `video`.
;;
;; (Bus conflicts, as for UxROM: real CNROM boards have them, and games
;; write to a byte that already holds the number. jsnes leaves them out,
;; so this does too.)
(deftype Cnrom [prg-rom prg-ram chr-rom video ^:mutable ^:unsynchronized-mutable bank]
  Cartridge
  (cpu-read [this addr]
    (cond
      (>= addr 0x8000) (bytes/at prg-rom (prg-offset this addr))
      (>= addr 0x6000) (bytes/at prg-ram (- addr 0x6000))
      :else nil))
  (prg-offset [_ addr] (bit-and (- addr 0x8000) (dec (bytes/size prg-rom))))
  (cpu-write! [_ addr value]
    (cond
      (>= addr 0x8000) (set! bank value)
      (>= addr 0x6000) (bytes/put! prg-ram (- addr 0x6000) value)))
  (prg [_] prg-rom)
  (chr [_] chr-rom)
  Saved
  (writable [_] (assoc (memory/writable video) :prg-ram prg-ram))
  (mapper-state [_] {:chr-bank bank})
  (set-mapper-state! [_ m] (set! bank (:chr-bank m)))
  (twin [_]
    (let [chr (bytes/copy chr-rom)]
      (Cnrom. (bytes/copy prg-rom) (bytes/copy prg-ram) chr (memory/twin video chr) bank)))
  memory/VideoMemory
  (video-read [_ addr]
    (if (< addr 0x2000)
      (let [banks (max 1 (quot (bytes/size chr-rom) 0x2000))]
        (bytes/at chr-rom (+ (* (mod bank banks) 0x2000) addr)))
      (memory/video-read video addr)))
  ;; (`video` ignores writes to tile ROM)
  (video-write! [_ addr value] (memory/video-write! video addr value)))

;; Mapper 66, the GxROM boards (the Super Mario Bros. / Duck Hunt cartridge,
;; Dragon Power, Gumshoe). One register, written anywhere from $8000 up:
;;
;;   --PP--CC   PP  which 32 KB of program ROM fills $8000-$FFFF
;;              CC  which 8 KB of tile ROM the PPU sees
;;
;; So it's AxROM's program switching with CNROM's tiles, and up to 128 KB
;; and 32 KB of them. As on AxROM, the interrupt vectors switch too, so
;; every bank the game runs from needs its own. The nametables are as on
;; NROM, so they're left to `video`.
;;
;; (Bus conflicts, as for UxROM: left out, as in jsnes. The boards have no
;; RAM at $6000 either; it's here as it is on the other cartridges.)
;;
;; See https://www.nesdev.org/wiki/GxROM
(deftype Gxrom [prg-rom prg-ram chr-rom video
                ^:mutable ^:unsynchronized-mutable prg-bank
                ^:mutable ^:unsynchronized-mutable chr-bank]
  Cartridge
  (cpu-read [this addr]
    (cond
      (>= addr 0x8000) (bytes/at prg-rom (prg-offset this addr))
      (>= addr 0x6000) (bytes/at prg-ram (- addr 0x6000))
      :else nil))
  ;; (the `mod` is of the whole offset, so 16 KB of program appears twice)
  (prg-offset [_ addr]
    (mod (+ (* prg-bank 0x8000) (- addr 0x8000)) (bytes/size prg-rom)))
  (cpu-write! [_ addr value]
    (cond
      (>= addr 0x8000) (do (set! prg-bank (bit-and (bit-shift-right value 4) 3))
                           (set! chr-bank (bit-and value 3)))
      (>= addr 0x6000) (bytes/put! prg-ram (- addr 0x6000) value)))
  (prg [_] prg-rom)
  (chr [_] chr-rom)
  Saved
  (writable [_] (assoc (memory/writable video) :prg-ram prg-ram))
  (mapper-state [_] {:prg-bank prg-bank :chr-bank chr-bank})
  (set-mapper-state! [_ m] (set! prg-bank (:prg-bank m)) (set! chr-bank (:chr-bank m)))
  (twin [_]
    (let [chr (bytes/copy chr-rom)]
      (Gxrom. (bytes/copy prg-rom) (bytes/copy prg-ram) chr (memory/twin video chr) prg-bank chr-bank)))
  memory/VideoMemory
  (video-read [_ addr]
    (if (< addr 0x2000)
      (let [banks (max 1 (quot (bytes/size chr-rom) 0x2000))]
        (bytes/at chr-rom (+ (* (mod chr-bank banks) 0x2000) addr)))
      (memory/video-read video addr)))
  ;; (`video` ignores writes to tile ROM)
  (video-write! [_ addr value] (memory/video-write! video addr value)))

(defprotocol Mirroring
  "For cartridges whose mapper changes the mirroring while the game runs.
  (The others keep what the iNES header says.)"
  (mirroring [cart] "How the nametables are arranged right now (see nes.ppu.memory)."))

(defn current-mirroring
  "How `cart` arranges the nametables right now, or `header-mirroring` if
  its mapper never changes that."
  [cart header-mirroring]
  (if (satisfies? Mirroring cart) (mirroring cart) header-mirroring))

;; Mapper 1, the MMC1 chip. It switches everything: program ROM in 16 or
;; 32 KB pieces, tiles in 4 or 8 KB pieces, and the mirroring too.
;;
;; It has four registers, but the game can't write a whole byte to one.
;; It writes one bit at a time, five times: bit 0 of each write to $8000
;; or above goes into a 'shift register', and on the fifth write the five
;; bits go into the register picked by that write's address:
;;
;;   $8000-$9FFF  control:   ---CPPMM
;;                  MM  mirroring: 0 single screen (the first 1 KB of
;;                      nametable RAM), 1 single screen (the second),
;;                      2 vertical, 3 horizontal
;;                  PP  program ROM: 0 or 1 one 32 KB bank at $8000;
;;                      2 the first bank fixed at $8000, switch $C000;
;;                      3 switch $8000, the last bank fixed at $C000
;;                  C   tiles: 0 one 8 KB bank; 1 two 4 KB banks
;;   $A000-$BFFF  tile bank at $0000 (in 4 KB units)
;;   $C000-$DFFF  tile bank at $1000 (only in 4 KB mode)
;;   $E000-$FFFF  program bank (in 16 KB units; bit 4 is for RAM, below)
;;
;; A write with bit 7 set starts over: it empties the shift register and
;; sets PP to 3. A game does that first, since it can't know how many bits
;; are already in there.
;;
;; In 32 KB mode the program bank's lowest bit is ignored, and in 8 KB mode
;; the tile bank's: the banks are counted in 16 and 4 KB either way.
;; Cartridges with 512 KB of program ROM (SUROM: Dragon Warrior III and
;; IV) use bit 4 of the tile bank at $0000 to pick which 256 KB half the
;; program banks are in.
;;
;; Where this differs from a real MMC1:
;; - The chip ignores a write that comes right after another one, on the
;;   next CPU cycle. That happens when a game uses INC or another
;;   read-modify-write instruction on $8000-$FFFF, which writes the old
;;   value back before the new one (see nes.cpu.core). jsnes's MMC1 takes
;;   both writes, and so does this one, as the cartridge doesn't see the
;;   CPU's cycles.
;; - Bit 4 of the program bank turns the RAM at $6000 off on most MMC1s.
;;   Left out here (the RAM is always on), as in jsnes.
;;
;; And where it differs from jsnes's MMC1 (jsnes/src/mappers/mapper1.js),
;; which this follows the hardware on:
;; - jsnes treats mirroring 1 as mirroring 0 (both the first 1 KB), and
;;   keeps the header's mirroring until a game asks for something other
;;   than 0.
;; - In 32 KB mode, jsnes doesn't ignore the bank's lowest bit, so bank 2
;;   there shows 16 KB banks 4 and 5, not 2 and 3.
;; - jsnes switches a bank in when the register is written, so changing
;;   the mode afterwards doesn't move anything until the next bank write.
;;   On the chip (and here) the mode applies straight away.
;;
;; See https://www.nesdev.org/wiki/MMC1
(defprotocol ^:private Mmc1Registers
  (load! [cart register value] "Register 0-3 (by the address's bits 13 and 14) gets `value`.")
  (tile-offset [cart addr] "Where tile address `addr` ($0000-$1FFF) is in the tile ROM or RAM."))

(deftype Mmc1 [prg-rom prg-ram chr-mem chr-ram? nametables
               ^:mutable ^:unsynchronized-mutable shift     ; bits so far, the first in bit 0
               ^:mutable ^:unsynchronized-mutable shifted   ; how many: 0-4
               ^:mutable ^:unsynchronized-mutable control
               ^:mutable ^:unsynchronized-mutable chr0
               ^:mutable ^:unsynchronized-mutable chr1
               ^:mutable ^:unsynchronized-mutable prg-bank
               ^:mutable ^:unsynchronized-mutable mirrors]  ; from control, as a keyword
  Cartridge
  (cpu-read [this addr]
    (cond
      (>= addr 0x8000) (bytes/at prg-rom (prg-offset this addr))
      (>= addr 0x6000) (bytes/at prg-ram (- addr 0x6000))
      :else nil))
  (prg-offset [_ addr]
    (let [banks (quot (bytes/size prg-rom) 0x4000)
          ;; which 256 KB half, on a 512 KB cartridge
          base (if (> banks 16) (bit-and chr0 0x10) 0)
          b (bit-and prg-bank 0x0F)
          high? (>= addr 0xC000)
          bank (case (bit-and (bit-shift-right control 2) 3)
                 (0 1) (+ (bit-and b 0x0E) (if high? 1 0))
                 2 (if high? b 0)
                 3 (if high? 0x0F b))]
      (+ (* (mod (+ base bank) banks) 0x4000) (bit-and addr 0x3FFF))))
  (cpu-write! [this addr value]
    (cond
      (>= addr 0x8000)
      (if (bit-test value 7)
        (do (set! shift 0) (set! shifted 0)
            (load! this 0 (bit-or control 0x0C)))
        (let [bits (bit-or shift (bit-shift-left (bit-and value 1) shifted))]
          (if (< shifted 4)
            (do (set! shift bits) (set! shifted (inc shifted)))
            (do (set! shift 0) (set! shifted 0)
                (load! this (bit-and (bit-shift-right addr 13) 3) bits)))))
      (>= addr 0x6000) (bytes/put! prg-ram (- addr 0x6000) value)))
  (prg [_] prg-rom)
  (chr [_] chr-mem)
  Saved
  (writable [_]
    (cond-> {:prg-ram prg-ram :nametables nametables} chr-ram? (assoc :chr-ram chr-mem)))
  (mapper-state [_]
    {:shift shift :shifted shifted :control control
     :chr0 chr0 :chr1 chr1 :prg-bank prg-bank :mirrors mirrors})
  (set-mapper-state! [_ m]
    (set! shift (:shift m)) (set! shifted (:shifted m)) (set! control (:control m))
    (set! chr0 (:chr0 m)) (set! chr1 (:chr1 m)) (set! prg-bank (:prg-bank m)) (set! mirrors (:mirrors m)))
  (twin [_]
    (Mmc1. (bytes/copy prg-rom) (bytes/copy prg-ram) (bytes/copy chr-mem) chr-ram? (bytes/copy nametables)
           shift shifted control chr0 chr1 prg-bank mirrors))
  Mirroring
  (mirroring [_] mirrors)
  memory/VideoMemory
  (video-read [this addr]
    (if (< addr 0x2000)
      (bytes/at chr-mem (tile-offset this addr))
      (bytes/at nametables (memory/nametable-offset mirrors addr))))
  (video-write! [this addr value]
    (if (< addr 0x2000)
      (when chr-ram? (bytes/put! chr-mem (tile-offset this addr) value))
      (bytes/put! nametables (memory/nametable-offset mirrors addr) value)))
  Mmc1Registers
  (load! [_ register value]
    (case register
      0 (do (set! control value)
            (set! mirrors (case (bit-and value 3)
                            0 :single-screen 1 :single-screen-b 2 :vertical 3 :horizontal)))
      1 (set! chr0 value)
      2 (set! chr1 value)
      3 (set! prg-bank value)))
  (tile-offset [_ addr]
    (let [banks (max 1 (quot (bytes/size chr-mem) 0x1000))
          bank (if (bit-test control 4)
                 (if (< addr 0x1000) chr0 chr1)
                 (+ (bit-and chr0 0x1E) (bit-shift-right addr 12)))]
      (+ (* (mod bank banks) 0x1000) (bit-and addr 0x0FFF)))))

;; Mapper 7, the AxROM boards (Battletoads, Marble Madness, Wizards &
;; Warriors). One register, written anywhere from $8000 up:
;;
;;   ---NPPPP   PPPP  which 32 KB of program ROM fills $8000-$FFFF
;;              N     which 1 KB of nametable RAM all four nametables show
;;
;; Nothing stays put when the bank switches, not even the interrupt
;; vectors, so these games keep a copy of the switching code and the
;; vectors in every bank. With a single screen of background there's no
;; next screen to scroll into: the game redraws the edges as it goes, or
;; keeps a second picture in the other 1 KB and flips to it. Tiles are 8 KB
;; of RAM.
;;
;; (Some of these boards have bus conflicts, as for UxROM. Left out, as in
;; jsnes. The boards have no RAM at $6000 either; it's here as it is on the
;; other cartridges, and the games don't look.)
;;
;; See https://www.nesdev.org/wiki/AxROM
(deftype Axrom [prg-rom prg-ram chr-mem chr-ram? nametables
                ^:mutable ^:unsynchronized-mutable bank
                ^:mutable ^:unsynchronized-mutable mirrors]
  Cartridge
  (cpu-read [this addr]
    (cond
      (>= addr 0x8000) (bytes/at prg-rom (prg-offset this addr))
      (>= addr 0x6000) (bytes/at prg-ram (- addr 0x6000))
      :else nil))
  ;; (the `mod` is of the whole offset, so 16 KB of program appears twice)
  (prg-offset [_ addr]
    (mod (+ (* bank 0x8000) (- addr 0x8000)) (bytes/size prg-rom)))
  (cpu-write! [_ addr value]
    (cond
      (>= addr 0x8000) (do (set! bank (bit-and value 0x0F))
                           (set! mirrors (if (bit-test value 4) :single-screen-b :single-screen)))
      (>= addr 0x6000) (bytes/put! prg-ram (- addr 0x6000) value)))
  (prg [_] prg-rom)
  (chr [_] chr-mem)
  Saved
  (writable [_]
    (cond-> {:prg-ram prg-ram :nametables nametables} chr-ram? (assoc :chr-ram chr-mem)))
  (mapper-state [_] {:prg-bank bank :mirrors mirrors})
  (set-mapper-state! [_ m] (set! bank (:prg-bank m)) (set! mirrors (:mirrors m)))
  (twin [_]
    (Axrom. (bytes/copy prg-rom) (bytes/copy prg-ram) (bytes/copy chr-mem) chr-ram? (bytes/copy nametables)
            bank mirrors))
  Mirroring
  (mirroring [_] mirrors)
  memory/VideoMemory
  (video-read [_ addr]
    (if (< addr 0x2000)
      (bytes/at chr-mem addr)
      (bytes/at nametables (memory/nametable-offset mirrors addr))))
  (video-write! [_ addr value]
    (if (< addr 0x2000)
      (when chr-ram? (bytes/put! chr-mem addr value))
      (bytes/put! nametables (memory/nametable-offset mirrors addr) value))))

;; Mapper 9, the MMC2 chip, made for one game: Punch-Out!! Its boxers are
;; huge, and drawn as background, which takes more different tiles than the
;; 256 a pattern table holds. So this chip switches tiles in the middle of
;; a line, without the CPU's help: it watches which tiles the PPU fetches,
;; and two of them, $FD and $FE, are signals.
;;
;; Each pattern table (4 KB of tiles) has two bank registers and a 'latch'
;; that says which is in use. When the PPU fetches tile $FD, that table's
;; latch turns to $FD, and the tiles after it come from the first bank;
;; tile $FE turns it back to the second. The game puts those tiles in the
;; nametable where it wants the switch.
;;
;;   $A000-$AFFF  ----PPPP  8 KB of program at $8000
;;                          (the last three 8 KB are always at $A000-$FFFF)
;;   $B000-$BFFF  ---CCCCC  4 KB of tiles at $0000 while its latch is $FD
;;   $C000-$CFFF  ---CCCCC                         ... while it's $FE
;;   $D000-$DFFF  ---CCCCC  4 KB of tiles at $1000 while its latch is $FD
;;   $E000-$EFFF  ---CCCCC                         ... while it's $FE
;;   $F000-$FFFF  -------M  mirroring: 0 vertical, 1 horizontal
;;
;; The latch turns once the second byte of the tile's row has been read, so
;; the signal tile itself still comes from the old bank. For the table at
;; $1000 any of the tile's 8 rows will do ($1FD8-$1FDF, $1FE8-$1FEF); for
;; the one at $0000 only the top row ($0FD8, $0FE8).
;;
;; Sprites' fetches count too, even those of sprite units with no sprite.
;; Those fetch tile $FF, which for 8x16 sprites is the pair of tiles $FE and
;; $FF at $1000, so with fewer than 8 sprites on a line the latch at $1000 is
;; back at $FE for the next. (That's why this has an `AddressBus`: so the
;; PPU doesn't leave those fetches out. Their row is taken to be the top one:
;; see nes.ppu.core/fetch-sprite!)
;;
;; What the latches are at power on isn't known; $FE here, as in jsnes. The
;; NES game's board has no RAM at $6000 (the arcade PlayChoice-10's does);
;; it's here as it is on the other cartridges.
;;
;; See https://www.nesdev.org/wiki/MMC2
(defn- mmc2-tile-offset
  "Where tile address `addr` ($0000-$1FFF) is in the tile memory, given the
  bank its half of the pattern tables shows."
  [chr-mem bank addr]
  (let [banks (max 1 (quot (bytes/size chr-mem) 0x1000))]
    (+ (* (mod bank banks) 0x1000) (bit-and addr 0x0FFF))))

(deftype Mmc2 [prg-rom prg-ram chr-mem chr-ram? nametables
               ^:mutable ^:unsynchronized-mutable prg-bank
               ^:mutable ^:unsynchronized-mutable fd0      ; the bank at $0000 while latch 0 is $FD
               ^:mutable ^:unsynchronized-mutable fe0      ; and while it's $FE
               ^:mutable ^:unsynchronized-mutable fd1      ; the same for $1000 and latch 1
               ^:mutable ^:unsynchronized-mutable fe1
               ^:mutable ^:unsynchronized-mutable latch0   ; 0xFD or 0xFE
               ^:mutable ^:unsynchronized-mutable latch1
               ^:mutable ^:unsynchronized-mutable mirrors]
  Cartridge
  (cpu-read [this addr]
    (cond
      (>= addr 0x8000) (bytes/at prg-rom (prg-offset this addr))
      (>= addr 0x6000) (bytes/at prg-ram (- addr 0x6000))
      :else nil))
  (prg-offset [_ addr]
    (let [n (quot (bytes/size prg-rom) 0x2000)
          slot (bit-and (bit-shift-right addr 13) 3)        ; 0-3: $8000 $A000 $C000 $E000
          bank (if (zero? slot) prg-bank (+ (- n 4) slot))]
      (+ (* (mod bank n) 0x2000) (bit-and addr 0x1FFF))))
  (cpu-write! [_ addr value]
    (cond
      (>= addr 0x8000)
      (case (int (bit-shift-right addr 12))
        (0x8 0x9) nil
        0xA (set! prg-bank (bit-and value 0x0F))
        0xB (set! fd0 (bit-and value 0x1F))
        0xC (set! fe0 (bit-and value 0x1F))
        0xD (set! fd1 (bit-and value 0x1F))
        0xE (set! fe1 (bit-and value 0x1F))
        0xF (set! mirrors (if (bit-test value 0) :horizontal :vertical)))
      (>= addr 0x6000) (bytes/put! prg-ram (- addr 0x6000) value)))
  (prg [_] prg-rom)
  (chr [_] chr-mem)
  Saved
  (writable [_]
    (cond-> {:prg-ram prg-ram :nametables nametables} chr-ram? (assoc :chr-ram chr-mem)))
  (mapper-state [_]
    {:prg-bank prg-bank :fd0 fd0 :fe0 fe0 :fd1 fd1 :fe1 fe1
     :latch0 latch0 :latch1 latch1 :mirrors mirrors})
  (set-mapper-state! [_ m]
    (set! prg-bank (:prg-bank m))
    (set! fd0 (:fd0 m)) (set! fe0 (:fe0 m)) (set! fd1 (:fd1 m)) (set! fe1 (:fe1 m))
    (set! latch0 (:latch0 m)) (set! latch1 (:latch1 m)) (set! mirrors (:mirrors m)))
  (twin [_]
    (Mmc2. (bytes/copy prg-rom) (bytes/copy prg-ram) (bytes/copy chr-mem) chr-ram? (bytes/copy nametables)
           prg-bank fd0 fe0 fd1 fe1 latch0 latch1 mirrors))
  Mirroring
  (mirroring [_] mirrors)
  memory/AddressBus
  ;; (only reads turn the latches: see `video-read`)
  (address! [_ _] nil)
  memory/Peek
  (video-peek [_ addr]
    (if (< addr 0x2000)
      (let [bank (if (< addr 0x1000)
                   (if (== latch0 0xFD) fd0 fe0)
                   (if (== latch1 0xFD) fd1 fe1))]
        (bytes/at chr-mem (mmc2-tile-offset chr-mem bank addr)))
      (bytes/at nametables (memory/nametable-offset mirrors addr))))
  memory/VideoMemory
  (video-read [this addr]
    (let [value (memory/video-peek this addr)]
      (when (< addr 0x2000)
        (cond
          (== addr 0x0FD8) (set! latch0 0xFD)
          (== addr 0x0FE8) (set! latch0 0xFE)
          (<= 0x1FD8 addr 0x1FDF) (set! latch1 0xFD)
          (<= 0x1FE8 addr 0x1FEF) (set! latch1 0xFE)))
      value))
  (video-write! [_ addr value]
    (if (< addr 0x2000)
      ;; (the MMC2 only comes with tile ROM, but a file can say otherwise)
      (when chr-ram?
        (let [bank (if (< addr 0x1000)
                     (if (== latch0 0xFD) fd0 fe0)
                     (if (== latch1 0xFD) fd1 fe1))]
          (bytes/put! chr-mem (mmc2-tile-offset chr-mem bank addr) value)))
      (bytes/put! nametables (memory/nametable-offset mirrors addr) value))))

;; ---------------------------------------------------------------------------
;; Cartridges that interrupt the CPU, and need to know the time

(defprotocol Irq
  "For cartridges that can interrupt the CPU (the MMC3)."
  (irq-since [cart]
    "When the cartridge pulled the CPU's IRQ line down to ask for an
    interrupt, by its clock (see `Clocked`), or -1 if it isn't.")
  (quiet-dots [cart]
    "How many dots the PPU can surely run before the cartridge could pull
    the line down, if the CPU leaves both of them alone meanwhile. (So the
    console can let the PPU run late: see nes.machine.)"))

(defprotocol Clocked
  "For cartridges that need to measure time (the MMC3, to tell a real
  change on the PPU's address lines from a blip)."
  (connect-clock! [cart clock] "From now on, `(clock)` gives the PPU's dots so far (nes.ppu.core/clock)."))

;; Mapper 4, the MMC3 chip: switching like MMC1's, but finer, and a counter
;; of lines that can interrupt the CPU partway down the picture. That's
;; how Super Mario Bros. 3 keeps its status bar still while the level
;; scrolls: the interrupt comes where the bar starts, and the game changes
;; the scroll there.
;;
;; Registers, in pairs (even and odd addresses in each 8 KB):
;;
;;   $8000 even  bank select: CP---RRR
;;                 RRR  which of the 8 bank registers $8001 writes next
;;                 P    program mode: 0 $8000 switchable, $C000 fixed to
;;                      the second last bank; 1 the other way round
;;                 C    tile mode: 1 swaps the two halves of the pattern tables
;;   $8001 odd   bank data, into register RRR:
;;                 R0 R1     2 KB of tiles at $0000, $0800 (C=0)
;;                 R2 to R5  1 KB of tiles at $1000, $1400, $1800, $1C00
;;                 R6 R7     8 KB of program at $8000 (or $C000), $A000
;;               The last 8 KB bank is always at $E000.
;;   $A000 even  mirroring: 0 vertical, 1 horizontal
;;   $A001 odd   program RAM protection (not here, below)
;;   $C000 even  the counter's reload value
;;   $C001 odd   reload the counter at its next clock
;;   $E000 even  interrupts off, and let go of one that's waiting
;;   $E001 odd   interrupts on
;;
;; The counter. The chip can't see the PPU's line number, but it can see
;; bit 12 of the PPU's address lines ('A12'), and it counts the times A12
;; goes up. A game that takes its background tiles from $0000 and its
;; sprites from $1000 (the usual way) makes A12 go up once a line, at dot
;; 261, when the sprites' fetches start. Each count: if the counter is 0,
;; or a reload was asked for, it's set to the reload value; if not, it
;; goes down by 1. Then if it's 0 and interrupts are on, the chip pulls the
;; CPU's IRQ line. A game sets the reload value to the number of lines it
;; wants to wait.
;;
;; A12 also goes up and down within a line, between fetches: the chip
;; ignores a rise unless A12 was low for a while first (about 3 CPU
;; cycles; here, 10 dots). So it really counts lines, not fetches.
;;
;; Where this differs from a real MMC3:
;; - $A001 can turn the RAM at $6000 off or make it read-only; ignored here,
;;   as in jsnes (the MMC6, a near twin, uses the same bits differently, and
;;   some files with mapper 4 are MMC6 games).
;; - There are two revisions of the chip, which differ when the reload value
;;   is 0. This is the later one (Super Mario Bros. 3, Mega Man 3): blargg's
;;   mmc3_test_2/6-MMC3_alt checks the earlier one, and fails here.
;;
;; And jsnes's MMC3 (jsnes/src/mappers/mapper4.js) counts at the end of every
;; line instead of watching A12, and reloads differently, so the two
;; consoles' interrupts can come on different lines.
;;
;; See https://www.nesdev.org/wiki/MMC3
(defn- mmc3-tile-offset
  "Where tile address `addr` ($0000-$1FFF) is in the MMC3's tile memory,
  given its bank select byte and bank registers."
  [chr-mem select banks addr]
  (let [;; tile mode 1 swaps the halves: $0000 is laid out as $1000 is in mode 0
        a (if (bit-test select 7) (bit-xor addr 0x1000) addr)
        kb (bit-shift-right a 10)                         ; which 1 KB: 0-7
        bank (if (< kb 4)
               ;; R0, R1: 2 KB each, so their lowest bit is ignored
               (+ (bit-and (bytes/at banks (bit-shift-right kb 1)) 0xFE) (bit-and kb 1))
               (bytes/at banks (- kb 2)))
        n (max 1 (quot (bytes/size chr-mem) 0x400))]
    (+ (* (mod bank n) 0x400) (bit-and a 0x3FF))))

(deftype Mmc3 [prg-rom prg-ram chr-mem chr-ram? nametables four-screen?
               banks                                          ; R0-R7 (a byte array)
               ^:mutable ^:unsynchronized-mutable select     ; the last $8000 write
               ^:mutable ^:unsynchronized-mutable mirrors
               ^:mutable ^:unsynchronized-mutable reload     ; $C000
               ^:mutable ^:unsynchronized-mutable counter
               ^:mutable ^:unsynchronized-mutable reload?    ; $C001 written
               ^:mutable ^:unsynchronized-mutable enabled?   ; $E001 / $E000
               ^:mutable ^:unsynchronized-mutable irq        ; when the IRQ line was pulled, or -1
               ^:mutable ^:unsynchronized-mutable a12        ; 0 or 1, as last seen
               ^:mutable ^:unsynchronized-mutable low-since  ; when A12 went low
               ^:mutable ^:unsynchronized-mutable clock]     ; nil, or a function
  Cartridge
  (cpu-read [this addr]
    (cond
      (>= addr 0x8000) (bytes/at prg-rom (prg-offset this addr))
      (>= addr 0x6000) (bytes/at prg-ram (- addr 0x6000))
      :else nil))
  (prg-offset [_ addr]
    (let [n (quot (bytes/size prg-rom) 0x2000)
          slot (bit-and (bit-shift-right addr 13) 3)        ; 0-3: $8000 $A000 $C000 $E000
          ;; program mode 1 swaps $8000 and $C000
          slot (if (and (bit-test select 6) (even? slot)) (bit-xor slot 2) slot)
          bank (case slot
                 0 (bytes/at banks 6)
                 1 (bytes/at banks 7)
                 2 (- n 2)
                 3 (- n 1))]
      (+ (* (mod bank n) 0x2000) (bit-and addr 0x1FFF))))
  (cpu-write! [_ addr value]
    (cond
      (>= addr 0x8000)
      (case (bit-or (bit-and addr 0x6000) (bit-and addr 1))
        0x0000 (set! select value)
        0x0001 (bytes/put! banks (bit-and select 7) value)
        0x2000 (when-not four-screen? (set! mirrors (if (bit-test value 0) :horizontal :vertical)))
        0x2001 nil
        0x4000 (set! reload value)
        0x4001 (do (set! counter 0) (set! reload? true))
        0x6000 (do (set! enabled? false) (set! irq -1))
        0x6001 (set! enabled? true))
      (>= addr 0x6000) (bytes/put! prg-ram (- addr 0x6000) value)))
  (prg [_] prg-rom)
  (chr [_] chr-mem)
  Saved
  (writable [_]
    (cond-> {:prg-ram prg-ram :nametables nametables :banks banks} chr-ram? (assoc :chr-ram chr-mem)))
  (mapper-state [_]
    {:select select :mirrors mirrors :reload reload :counter counter :reload? reload?
     :enabled? enabled? :irq irq :a12 a12 :low-since low-since})
  (set-mapper-state! [_ m]
    (set! select (:select m)) (set! mirrors (:mirrors m)) (set! reload (:reload m))
    (set! counter (:counter m)) (set! reload? (:reload? m)) (set! enabled? (:enabled? m))
    (set! irq (:irq m)) (set! a12 (:a12 m)) (set! low-since (:low-since m)))
  (twin [_]
    (Mmc3. (bytes/copy prg-rom) (bytes/copy prg-ram) (bytes/copy chr-mem) chr-ram? (bytes/copy nametables)
           four-screen? (bytes/copy banks)
           select mirrors reload counter reload? enabled? irq a12 low-since nil))
  Irq
  (irq-since [_] irq)
  (quiet-dots [_]
    (if (or (not enabled?) (>= irq 0))
      0xFFFFFF                                 ; not until the CPU writes here
      ;; The interrupt comes with count number `counts`. The next count
      ;; could be right away, but after each one A12 has to be low for 10
      ;; dots by the clock: 9 real ones, across the dot odd frames skip.
      (let [counts (if (or (zero? counter) reload?) (inc reload) counter)]
        (* 9 (dec counts)))))
  Clocked
  (connect-clock! [_ f] (set! clock f))
  Mirroring
  (mirroring [_] mirrors)
  memory/AddressBus
  (address! [_ addr]
    (let [high (bit-and (bit-shift-right addr 12) 1)]
      (when-not (== high a12)
        (set! a12 high)
        (if (zero? high)
          (set! low-since (if clock (clock) 0))
          ;; a rise, after long enough low: a count
          (when (or (nil? clock) (>= (- (clock) low-since) 10))
            (if (or (zero? counter) reload?)
              (do (set! counter reload) (set! reload? false))
              (set! counter (dec counter)))
            (when (and (zero? counter) enabled? (neg? irq))
              (set! irq (if clock (clock) 0))))))))
  memory/VideoMemory
  (video-read [this addr]
    (memory/address! this addr)
    (if (< addr 0x2000)
      (bytes/at chr-mem (mmc3-tile-offset chr-mem select banks addr))
      (bytes/at nametables (memory/nametable-offset mirrors addr))))
  (video-write! [this addr value]
    (memory/address! this addr)
    (if (< addr 0x2000)
      (when chr-ram? (bytes/put! chr-mem (mmc3-tile-offset chr-mem select banks addr) value))
      (bytes/put! nametables (memory/nametable-offset mirrors addr) value))))

(def mappers
  "The mappers this console has, by iNES number: the functions that make
  each one's cartridge from its parts."
  {0 (fn [{:keys [prg-rom prg-ram chr-mem video]}] (->Nrom prg-rom prg-ram chr-mem video))
   1 (fn [{:keys [prg-rom prg-ram chr-mem chr-ram? mirroring]}]
       ;; At power on: program mode 3 (the reset code is in the last bank,
       ;; at $C000, where the CPU looks for it), the rest zero, and the
       ;; header's mirroring until the game sets its own.
       (->Mmc1 prg-rom prg-ram chr-mem chr-ram? (bytes/make (memory/nametable-ram-size mirroring)) 0 0 0x0C 0 0 0 mirroring))
   4 (fn [{:keys [prg-rom prg-ram chr-mem chr-ram? mirroring]}]
       ;; Every register 0 at power on (a real one's are random), so the
       ;; first and second program banks are at $8000 and $A000 until the
       ;; game picks; the last bank, with the reset code, is at $E000.
       (->Mmc3 prg-rom prg-ram chr-mem chr-ram? (bytes/make (memory/nametable-ram-size mirroring))
               (= mirroring :four-screen) (let [b (bytes/make 8)] (bytes/put! b 7 1) b)
               0 mirroring 0 0 false false -1 0 0 nil))
   2 (fn [{:keys [prg-rom prg-ram chr-mem video]}] (->Uxrom prg-rom prg-ram chr-mem video 0))
   3 (fn [{:keys [prg-rom prg-ram chr-mem video]}] (->Cnrom prg-rom prg-ram chr-mem video 0))
   ;; (the header's mirroring means nothing here)
   7 (fn [{:keys [prg-rom prg-ram chr-mem chr-ram?]}]
       (->Axrom prg-rom prg-ram chr-mem chr-ram? (bytes/make 0x800) 0 :single-screen))
   ;; (the header's mirroring until the game sets its own)
   9 (fn [{:keys [prg-rom prg-ram chr-mem chr-ram? mirroring]}]
       (->Mmc2 prg-rom prg-ram chr-mem chr-ram? (bytes/make (memory/nametable-ram-size mirroring))
               0 0 0 0 0 0xFE 0xFE mirroring))
   66 (fn [{:keys [prg-rom prg-ram chr-mem video]}] (->Gxrom prg-rom prg-ram chr-mem video 0 0))})

(def mapper-list
  "The mappers this console has, in words: \"0, 1 and 2\"."
  (let [[last-one & others] (reverse (sort (keys mappers)))]
    (str (apply str (interpose ", " (reverse others))) " and " last-one)))

(defn supported?
  "Can this console run a cartridge with this mapper?"
  [mapper]
  (contains? mappers mapper))

(defn load
  "A cartridge from the bytes of an iNES file. Throws if its mapper isn't
  one we have (see `mappers`)."
  [file]
  (let [{:keys [mapper prg-size chr-size chr-ram? mirroring trainer?] :as header} (rom/parse-header file)
        _ (when-not header (throw (ex-info "Not an iNES (.nes) file" {})))
        make (or (mappers mapper)
                 (throw (ex-info (str "Mapper " mapper " (" (get rom/mapper-names mapper "unknown")
                                      ") isn't in NES.cljs's console yet: only mappers "
                                      mapper-list ". jsnes can run it.")
                                 {:mapper mapper})))
        start (+ 16 (if trainer? 512 0))
        prg-rom (bytes/make prg-size)
        chr-mem (bytes/make (if chr-ram? 0x2000 chr-size))]
    (bytes/copy-into! prg-rom (bytes/slice file start (+ start prg-size)) 0)
    (when-not chr-ram?
      (bytes/copy-into! chr-mem (bytes/slice file (+ start prg-size) (+ start prg-size chr-size)) 0))
    (make {:prg-rom prg-rom
           :prg-ram (bytes/make 0x2000)
           :chr-mem chr-mem
           :chr-ram? chr-ram?
           :mirroring mirroring
           :video (memory/video-memory {:chr chr-mem :chr-ram? chr-ram? :mirroring mirroring})})))
