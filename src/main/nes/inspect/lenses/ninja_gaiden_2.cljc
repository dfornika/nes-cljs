(ns nes.inspect.lenses.ninja-gaiden-2
  "Lenses for Ninja Gaiden II: The Dark Sword of Chaos (USA), Tecmo, 1990.

  Addresses from TASVideos' page on the game, and a disassembly with the
  same names and notes on some of them:
  - https://tasvideos.org/GameResources/NES/NinjaGaiden2
  - https://github.com/benolee/ninja-gaiden-ii-disassembly

  Not yet checked against the game running in this emulator.

  Things to know:
  - Numbers for the screen (score, time, ninpo) are kept one digit to a
    byte, the last digit first. Ninpo is kept a second time as a plain
    number, which is the one that decides whether you can use a weapon.
    Change that and the screen doesn't follow.
  - Of the weapons, the disassembly names the windmill star and the
    invincible fire wheel. The others are worked out from what its code
    does: one goes up, one goes down, one goes straight and is cheapest.
  - Everything that moves is in one of 24 slots. Slot 0 is Ryu, 1 and 2 his
    shadows, 8-10 his weapons, 11-23 enemies. Bosses are in 23.
  - An enemy's number changes with what it's doing."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]))

(def sha1
  "Ninja Gaiden II - The Dark Sword of Chaos (USA), without its header. See
  nes.rom/rom-hash."
  "951a19474a1d9c2984f3d966fbc41c0f0360105e")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))

(defn- digits-last-first
  "A number kept one digit to a byte, `n` of them, the last digit first."
  [addr n]
  [:fn (fn [s] (reduce #(+ (* 10 %1) %2) 0 (rseq (snapshot/cpu-bytes s addr n))))])

(def ^:private weapons
  {0 "throwing star" 1 "windmill star" 2 "Art of the Fire Wheel" 3 "fire dragon balls" 4 "invincible fire wheel"})

(def ryu
  [[:health [:u8 0x0080]]
   [:lives [:u8 0x00A5]]
   [:ninpo [:u8 0x00AE]]
   [:ninpo-can-be [:u8 0x00AF]]
   [:weapon [:enum 0x007D weapons]]
   [:shadows [:bits 0x0048 {:first 1 :second 2}]]
   [:x-on-screen [:u8 0x0550]]
   [:y [:u8 0x0580]]
   [:x-speed [:s8 0x05B0]]
   [:y-speed [:s8 0x05E0]]
   [:facing-left [:bits 0x04F0 {:left 6}]]
   [:doing [:bits 0x0520 {:in-the-air 6 :wall-jump 5 :jump 4 :sword 2 :crouching 1 :weapon 0}]]
   [:hurt-timer [:u8 0x0068]]])

(defn- stage
  "Such as \"7-2\": both numbers are in one byte."
  [s]
  (let [b (byte-at s 0x009B)]
    (str (bit-and (bit-shift-right b 3) 15) "-" (bit-and b 7))))

(def game
  [[:stage [:fn stage]]
   [:level-number [:u8 0x007E]]
   [:score (digits-last-first 0x00A1 4)]
   [:time (digits-last-first 0x00AB 3)]
   [:ninpo-on-screen (digits-last-first 0x00A8 3)]
   [:enemy-health-bar [:u8 0x0081]]
   [:boss-fight [:bits 0x004D {:on 4}]]
   [:wind-timer [:u8 0x0042]]
   [:level-screens [:u8 0x007F]]
   [:scrolled-to [:u16 0x003A]]
   [:paused [:bits 0x0052 {:paused 7}]]
   [:buttons-held [:bits 0x0012 {:right 0 :left 1 :down 2 :up 3 :start 4 :select 5 :b 6 :a 7}]]
   [:frame-counter [:u8 0x00C1]]])

(def enemy-names
  "Numbers an enemy uses as it goes about its business: {number name}."
  (into {} (for [[nm ids] {"grunt" [0x10 0x11 0x7E]
                           "sprinter" [0x12 0x13 0x2E 0x2F 0x7D]
                           "bat" [0x14 0x15 0x7B]
                           "bird" [0x17]
                           "hopping eye" [0x18 0x1A 0x1B 0x1C 0x1D 0x1E 0x30 0x7F 0x82 0x83]
                           "bazooka" [0x1F 0x20 0x21 0x22]
                           "bazooka shell" [0x23]
                           "blob" [0x25 0x26 0x27 0x28 0x29 0x2A 0x2B 0x2C 0x2D 0x32 0x33 0x40 0x41 0x42 0x43]
                           "flame" [0x34 0x44 0x45]
                           "bomberhead" [0x35 0x36 0x37 0x38 0x39]
                           "bomberhead's disc" [0x3E]
                           "rock thrower" [0x3A 0x3B 0x3C 0x3D]
                           "shot" [0x3F]
                           "crawler" [0x46 0x80]
                           "wall spider" [0x48 0x49 0x4A 0x4B 0x4C 0x4D 0x4E]
                           "rock" [0x4F 0x50]
                           "pumpkin head" [0x5B 0x5C 0x5D 0x6F 0x70]
                           "pumpkin head's shot" [0x5E]
                           "Malth" [0x5F 0x60 0x61 0x62]
                           "Malth's lightning" [0x63 0x64]
                           "Basaquer" [0x31 0x6A 0x6B 0x6C]
                           "Basaquer's shot" [0x6E]
                           "rolling man" [0x71 0x72 0x73 0x74]
                           "trampoline ninja" [0x75 0x76 0x77]
                           "Dando the Cursed" [0x78 0x84 0x85 0x86 0x87]
                           "Baron Spider" [0x88 0x89 0x8A 0x8B 0x8E 0x90 0x91 0x93 0x94]
                           "Baron Spider's spider" [0x8D]
                           "Funky Dynamite" [0x95 0x96 0x97 0x98 0x99 0xC3]
                           "gone" [0x04 0x05]}
                 id ids]
             [id nm])))

(defn- slot-in-use?
  "Slots 8-15 have a bit each in $0049, and 16-23 in $004A."
  [s slot]
  (bit-test (byte-at s (if (< slot 16) 0x0049 0x004A)) (mod slot 8)))

(defn enemies-in-use
  "The enemy slots (11-23) in use."
  [s]
  (vec (for [i (range 11 24)
             :when (slot-in-use? s i)
             :let [type (byte-at s (+ 0x04D8 i))
                   state (byte-at s (+ 0x0520 i))]]
         {:slot i
          :type (enemy-names type type)
          :x (byte-at s (+ 0x0550 i))
          :y (byte-at s (+ 0x0580 i))
          :health (byte-at s (+ 0x05F8 i))
          :touch-damage (byte-at s (+ 0x0670 i))
          :boss (bit-test state 5)
          :shot (bit-test state 4)})))

(def enemies
  [[:enemies [:fn enemies-in-use]]
   [:boss-health [:u8 0x060F]]
   [:health [:array 0x0603 13 :u8]]])

(lens/game! sha1 "Ninja Gaiden II: The Dark Sword of Chaos (USA)")
(lens/register! {:rom sha1 :name "Ryu" :fields ryu
                 :doc "Health (16 is full), lives, ninpo, weapon, and his shadows: tick them to have two."})
(lens/register! {:rom sha1 :name "Game" :fields game
                 :doc "Stage, score, time, and the enemy's health bar."})
(lens/register! {:rom sha1 :name "Enemies" :fields enemies
                 :doc "The thirteen slots for enemies and what they throw."})
