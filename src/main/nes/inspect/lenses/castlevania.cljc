(ns nes.inspect.lenses.castlevania
  "Lenses for Castlevania (USA), Konami, 1987.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), checked against a disassembly of the
  game:
  - https://datacrystal.tcrf.net/wiki/Castlevania_(NES,_Famicom_Disk_System)/RAM_map
  - https://github.com/josephstevenspgh/Castlevania-Labelled-Disassembly

  Not yet checked against the game running in this emulator. Neither
  source says which of the two US versions it's about; both get the lenses.

  From the disassembly, not on the wiki: the score and the time are decimal
  with the last digits first, but hearts are a plain number (they're made
  decimal to be shown). Health is 64 when full. The whip is 0, 1 or 2.

  Everything that moves is in one of 28 slots, with a table for each thing
  to know about it: $0434 (what it is), $0354 (y), $038C (x), $046C (what
  it's doing). Slot 0 is Simon, 1-2 his whip, 3-13 enemies, 14-19 candles,
  20-22 the weapons he throws, 23 treasure and platforms, 24-27 rubble."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]))

(def sha1
  "Castlevania (USA), without its header. See nes.rom/rom-hash."
  "ee09b857c90916edd92a20c463485a610b0a76fd")

(def rev-1-sha1
  "Castlevania (USA) (Rev 1), without its header."
  "3dcb69a8c861c041aeb56c04e39adf6d332eda3a")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))

(def ^:private weapons
  {0 "none" 0x08 "dagger" 0x09 "cross" 0x0A "rosary" 0x0B "holy water" 0x0D "axe" 0x0F "stopwatch"})

(def simon
  [[:health [:u8 0x0045]]
   [:health-shown [:u8 0x0044]]
   [:hearts [:u8 0x0071]]
   [:lives [:u8 0x002A]]
   [:whip [:enum 0x0070 {0 "leather" 1 "chain" 2 "long chain"}]]
   [:weapon [:enum 0x015B weapons]]
   [:shots [:enum 0x0064 {0 "one" 1 "double" 2 "triple"}]]
   [:doing [:enum 0x046C {0 "walking" 1 "jumping" 2 "attacking" 3 "ducking" 4 "on the stairs" 5 "knocked back"
                          6 "going to the stairs" 7 "dropping" 8 "dead" 9 "stunned"}]]
   [:x-in-stage [:u16 0x0040]]
   [:y [:u8 0x003F]]
   [:cant-be-hurt-for [:u8 0x005B]]])

(def game
  [[:score [:bcd-le 0x07FC 3]]
   [:time [:bcd-le 0x0042 2]]
   [:stage [:u8 0x0028]]
   [:start-again-from-stage [:u8 0x0029]]
   [:times-finished [:u8 0x002B]]
   [:scrolled-to [:u16 0x002E]]
   [:boss-health [:u8 0x01A9]]
   [:paused [:bool 0x0022]]
   [:mode [:enum 0x0018 {0 "switching on" 1 "title" 2 "demo" 3 "starting" 4 "introduction" 5 "playing"
                         6 "starting again" 7 "game over" 8 "going through a door" 9 "walking by himself"
                         0x0A "entering the castle" 0x0B "climbing by himself" 0x0C "score and map"
                         0x0D "continue?" 0x0E "falling" 0x0F "ending"}]]])

(defn- slot-is [i]
  (cond (= i 0) "Simon" (<= i 2) "whip" (<= i 13) "enemy" (<= i 19) "candle"
        (<= i 22) "weapon" (= i 23) "treasure or platform" :else "rubble"))

(defn slots-in-use
  "The slots with something in them."
  [s]
  (vec (for [i (range 28)
             :let [type (byte-at s (+ 0x0434 i))]
             ;; Simon's is 0 when he isn't attacking
             :when (or (zero? i) (pos? type))]
         {:slot i :is (slot-is i) :type type
          :x (byte-at s (+ 0x038C i))
          :y (byte-at s (+ 0x0354 i))
          :doing (byte-at s (+ 0x046C i))})))

(def objects [[:in-use [:fn slots-in-use]]])

(doseq [[rom title] {sha1 "Castlevania (USA)", rev-1-sha1 "Castlevania (USA) (Rev 1)"}]
  (lens/game! rom title)
  (lens/register! {:rom rom :name "Simon" :fields simon
                   :doc "Simon's health (64 is full), hearts, whip and weapon, and where he is."})
  (lens/register! {:rom rom :name "Game" :fields game
                   :doc "Score, time, stage, and the boss's health."})
  (lens/register! {:rom rom :name "Objects" :fields objects
                   :doc "The 28 slots for what's on screen: Simon, enemies, candles, thrown weapons."}))
