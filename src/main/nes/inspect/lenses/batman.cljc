(ns nes.inspect.lenses.batman
  "Lenses for Batman: The Video Game (USA), Sunsoft, 1990.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), and for the level and the bosses, from
  a script that times speedruns by watching the game's memory:
  - https://datacrystal.tcrf.net/wiki/Batman:_The_Video_Game_(NES)/RAM_map
  - https://github.com/BroDMax/Batman-NES-autosplitter

  Not yet checked against the game running in this emulator, and unlike
  the other games' lenses, there's no disassembly to check them against.

  Things to know:
  - A level's number goes up by two at a time: 0 is 1-1, 2 is 1-2.
  - A boss is beaten when its health goes below zero.
  - There are 16 object slots. The wiki doesn't say how the game marks one
    as empty; here it's taken to be when its action is 0."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]))

(def sha1
  "Batman - The Video Game (USA), without its header. See nes.rom/rom-hash."
  "a6c56ac787ff11a67921867ffc9f79a57a382657")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))
(defn- place [s high low] (+ (* 256 (byte-at s high)) (byte-at s low)))

(def ^:private levels
  (zipmap (iterate #(+ 2 %) 0)
          (for [[stage parts] [[1 3] [2 4] [3 4] [4 4] [5 3]], part (range 1 (inc parts))]
            (str stage "-" part))))

(def batman
  [[:health [:u8 0x00B7]]
   [:lives [:u8 0x00BE]]
   [:ammo [:u8 0x00B8]]
   [:weapon [:enum 0x00A6 {0 "fists" 0x50 "Batarang" 0x60 "ninja stars" 0xC0 "gun"}]]
   ;; which screen, how far across it, and a fraction of a pixel
   [:x-in-level [:fn #(place % 0x00D3 0x00D4)]]
   [:y-in-level [:fn #(place % 0x00D0 0x00D1)]]
   [:x-on-screen [:u8 0x00D7]]
   [:y-on-screen [:u8 0x00D6]]])

(def game
  [[:level [:enum 0x0088 levels]]
   [:boss-health [:s8 0x05E0]]
   [:boss-health-2 [:s8 0x05E1]]
   [:machine-health [:s8 0x05E3]]
   [:buttons-held [:bits 0x00F7 {:right 0 :left 1 :down 2 :up 3 :start 4 :select 5 :b 6 :a 7}]]
   [:timer [:u8 0x00B4]]])

(defn objects-in-use
  "The object slots (0-15) that are doing something."
  [s]
  (vec (for [i (range 16)
             :let [action (byte-at s (+ 0x0540 i))]
             :when (pos? action)]
         {:slot i
          :action action
          :x-in-level (place s (+ 0x0580 i) (+ 0x0590 i))
          :y-in-level (place s (+ 0x05A0 i) (+ 0x05B0 i))})))

(def objects [[:objects [:fn objects-in-use]]])

(lens/game! sha1 "Batman: The Video Game (USA)")
(lens/register! {:rom sha1 :name "Batman" :fields batman
                 :doc "Batman's health, lives, ammo and weapon, and where he is."})
(lens/register! {:rom sha1 :name "Game" :fields game
                 :doc "The level, and the boss's health. Some bosses are two enemies, with a health each; machine-health is for the machine at the end of 2-4."})
(lens/register! {:rom sha1 :name "Objects" :fields objects
                 :doc "The 16 slots for enemies and other things that move."})
