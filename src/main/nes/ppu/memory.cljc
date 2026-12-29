(ns nes.ppu.memory
  "What the PPU's addresses lead to.

  The PPU has its own 16 KB address space, separate from the CPU's:

    $0000-$1FFF  the two pattern tables: tile graphics, on the cartridge
                 (CHR ROM, or CHR RAM the game fills in itself)
    $2000-$2FFF  four nametables of 1 KB each: the background
    $3000-$3EFF  the nametables again (a repeat of $2000-$2EFF)
    $3F00-$3FFF  palette RAM, which is inside the PPU (see nes.ppu.registers)

  There's only 2 KB of nametable RAM in the console, enough for two
  nametables, not four. The cartridge decides which two of the four
  addresses show the same RAM. That's 'mirroring':

    :horizontal  $2000 = $2400 and $2800 = $2C00 (for scrolling up and down)
    :vertical    $2000 = $2800 and $2400 = $2C00 (for scrolling sideways)
    :single-screen, :single-screen-b   all four show the same 1 KB
    :four-screen the cartridge brings 2 KB more, so all four are different

  The PPU reaches all of this through the `VideoMemory` protocol, so a
  cartridge with bank switching (a mapper) can decide for itself what's
  where. `video-memory` is the simplest kind: the tiles fixed, mirroring
  fixed, which is what mapper 0 cartridges have."
  (:require [nes.bytes :as bytes]))

(defprotocol VideoMemory
  (video-read [m addr]
    "The byte at PPU address `addr` ($0000-$3EFF).")
  (video-write! [m addr value]
    "Store `value` at PPU address `addr` ($0000-$3EFF). Writes to tile
    graphics in ROM are ignored, as on a real cartridge."))

(defprotocol AddressBus
  "For video memory that watches the PPU's address lines, not only what's
  read and written (the MMC3 cartridge does: see nes.cartridge). Outside
  drawing, the PPU's address bus shows v, so setting v with PPUADDR, or
  moving it on with a PPUDATA access, changes the address lines without
  any read."
  (address! [m addr]
    "The PPU's address lines now show `addr` ($0000-$3FFF)."))

(defprotocol Peek
  "For video memory where reading changes something (the MMC2 cartridge
  switches tiles when certain ones are read: see nes.cartridge)."
  (video-peek [m addr] "As `video-read`, but nothing changes."))

(defn look
  "The byte at PPU address `addr` ($0000-$3EFF), for looking from outside
  (the page's views): the game mustn't be able to tell."
  [m addr]
  (if (satisfies? Peek m) (video-peek m addr) (video-read m addr)))

(defn nametable-offset
  "Where nametable address `addr` ($2000-$3EFF) is in nametable RAM, given
  the cartridge's `mirroring`. Bits 10 and 11 of the address pick one of the
  four nametables; mirroring says which of the RAM's 1 KB halves that is."
  [mirroring addr]
  (let [within (bit-and addr 0x3FF)              ; where in the 1 KB nametable
        table (bit-and (bit-shift-right addr 10) 3)] ; which of the four: 0-3
    (case mirroring
      :horizontal    (bit-or within (bit-shift-left (bit-shift-right table 1) 10))
      :vertical      (bit-or within (bit-shift-left (bit-and table 1) 10))
      :single-screen within
      :single-screen-b (bit-or within 0x400)
      :four-screen   (bit-or within (bit-shift-left table 10)))))

(defn- nametable-starts
  "Where each of the four nametables begins in nametable RAM."
  [mirroring]
  (let [starts (bytes/make-words 4)]
    (dotimes [n 4]
      (bytes/put-word! starts n (nametable-offset mirroring (+ 0x2000 (* n 0x400)))))
    starts))

(defn nametable-ram-size
  "Bytes of nametable RAM needed for `mirroring`: 2 KB, or 4 KB with four screens."
  [mirroring]
  (if (= mirroring :four-screen) 4096 2048))

;; `starts`: where each of the four nametables begins in nametable RAM. (Kept
;; ready, as the PPU reads nametables about a million times a second.)
(deftype FixedVideoMemory [chr chr-ram? starts nametables]
  VideoMemory
  (video-read [_ addr]
    (if (< addr 0x2000)
      (bytes/at chr addr)
      (bytes/at nametables (+ (bytes/word-at starts (bit-and (bit-shift-right addr 10) 3))
                              (bit-and addr 0x3FF)))))
  (video-write! [_ addr value]
    (if (< addr 0x2000)
      (when chr-ram? (bytes/put! chr addr value))
      (bytes/put! nametables (+ (bytes/word-at starts (bit-and (bit-shift-right addr 10) 3))
                                (bit-and addr 0x3FF))
                  value))))

(defn video-memory
  "Video memory with the tiles and mirroring fixed (as on a mapper 0
  cartridge). Options:

    :chr        8 KB of tile graphics (a byte array). Without it, 8 KB of CHR RAM.
    :chr-ram?   whether the tiles can be written (default: true without :chr)
    :mirroring  as above (default :horizontal)"
  [{:keys [chr chr-ram? mirroring] :or {mirroring :horizontal}}]
  (->FixedVideoMemory (or chr (bytes/make 0x2000))
                      (if (some? chr-ram?) chr-ram? (nil? chr))
                      (nametable-starts mirroring)
                      (bytes/make (nametable-ram-size mirroring))))

;; For save states (see nes.cartridge/Saved)

(defn writable
  "The memories in `video` (from `video-memory`) that a game can write, by
  name: :nametables, and :chr-ram if its tiles are in RAM."
  [^FixedVideoMemory video]
  (cond-> {:nametables (.-nametables video)}
    (.-chr-ram? video) (assoc :chr-ram (.-chr video))))

(defn twin
  "A copy of `video` that shares nothing with it, on tile memory `chr`."
  [^FixedVideoMemory video chr]
  (->FixedVideoMemory chr (.-chr-ram? video) (.-starts video) (bytes/copy (.-nametables video))))
