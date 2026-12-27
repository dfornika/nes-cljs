(ns nes.rom
  "Reading NES ROM files.

  Most NES ROMs found today are in the iNES format (`.nes` files). An iNES
  file is a 16-byte header followed by the cartridge's contents:

    [header: 16 bytes] [trainer: 512 bytes, rare] [PRG ROM] [CHR ROM]

  - PRG ROM ('program') is the game's code and data, which the CPU reads.
    It comes in 16 KB banks.
  - CHR ROM ('character') is the graphics: 8x8 pixel tiles that the PPU
    draws to the screen. It comes in 8 KB banks. Some games have no CHR
    ROM and instead use CHR RAM, which the game fills in itself.

  The header says how big each part is, and which 'mapper' the cartridge
  uses. A mapper is extra hardware on the cartridge that lets a game hold
  more PRG/CHR than the NES can see at once, by swapping banks in and out.

  See https://www.nesdev.org/wiki/INES"
  (:require [nes.bytes :as bytes]
            [nes.sha1 :refer [sha1]]))

(def ^:private magic
  "Every iNES file starts with these four bytes: 'N' 'E' 'S' and $1A."
  [0x4E 0x45 0x53 0x1A])

(def prg-bank-size 16384)
(def chr-bank-size 8192)

(defn ines?
  "True if `bytes` (a byte array) starts with the iNES magic number."
  [bytes]
  (and (>= (bytes/size bytes) 16)
       (= magic (mapv #(bytes/at bytes %) (range 4)))))

(defn- bit? [byte n]
  (bit-test byte n))

(defn parse-header
  "Decode the 16-byte iNES header of `bytes` (a byte array) into a map.

  Returns nil if `bytes` isn't an iNES file."
  [bytes]
  (when (ines? bytes)
    (let [prg-banks (bytes/at bytes 4)
          chr-banks (bytes/at bytes 5)
          flags6    (bytes/at bytes 6)
          flags7    (bytes/at bytes 7)
          ;; The mapper number is split across two bytes: its low four
          ;; bits are the top half of flags 6, its high four bits are the
          ;; top half of flags 7.
          ;;
          ;; Except that in the 1990s, before flags 7 meant anything, a tool
          ;; for copying ROMs signed its name in the unused bytes 7-15:
          ;; "DiskDude!". Read as flags, the D ($44) turns mapper 1 into 65.
          ;; The last four bytes should be zero, so if they aren't, someone
          ;; has written there, and flags 7 can't be trusted. (In the newer
          ;; NES 2.0 kind of header, they do have a meaning.)
          nes2?     (= 2 (bit-and (bit-shift-right flags7 2) 3))
          scribbled? (and (not nes2?) (some #(pos? (bytes/at bytes %)) (range 12 16)))
          mapper    (bit-or (bit-shift-right flags6 4)
                            (if scribbled? 0 (bit-and flags7 0xF0)))]
      {:prg-banks   prg-banks
       :prg-size    (* prg-banks prg-bank-size)
       :chr-banks   chr-banks
       :chr-size    (* chr-banks chr-bank-size)
       :chr-ram?    (zero? chr-banks)
       :mapper      mapper
       ;; How the PPU's two screens' worth of background ('nametables')
       ;; are laid out, which decides which way the game can scroll.
       :mirroring   (cond (bit? flags6 3) :four-screen
                          (bit? flags6 0) :vertical
                          :else           :horizontal)
       :battery?    (bit? flags6 1)
       :trainer?    (bit? flags6 2)
       :nes2?       nes2?})))

(def mapper-names
  "Names of the most common mappers, by iNES mapper number."
  {0 "NROM" 1 "MMC1" 2 "UxROM" 3 "CNROM" 4 "MMC3" 5 "MMC5" 7 "AxROM"
   9 "MMC2" 10 "MMC4" 11 "Color Dreams" 66 "GxROM"})

(defn rom-hash
  "The SHA-1 of the ROM's contents without its 16-byte header, as hex.
  This identifies a game however its file is named, and is the hash ROM
  databases like No-Intro list (as \"SHA-1 without header\").

  Some files have a little extra on the end, such as a title or zeros,
  which isn't part of the game. The header says how big the game is, so
  anything past that is left out."
  [bytes]
  (let [{:keys [prg-banks prg-size chr-size trainer? nes2?]} (parse-header bytes)
        end (+ 16 (if trainer? 512 0) (or prg-size 0) (or chr-size 0))]
    ;; (an NES 2.0 header can keep part of the sizes elsewhere, so those
    ;; files are taken whole)
    (sha1 (if (and prg-banks (pos? prg-banks) (not nes2?) (< end (bytes/size bytes)))
            (bytes/slice bytes 16 end)
            (bytes/slice bytes 16)))))
