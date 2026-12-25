(ns nes.inspect.lenses.metroid
  "Lenses for Metroid (USA), Nintendo, 1987.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), checked against a commented disassembly
  of the game:
  - https://datacrystal.tcrf.net/wiki/Metroid/RAM_map
  - https://datacrystal.tcrf.net/wiki/Metroid/TBL (the fonts)
  - https://github.com/nmikstas/metroid-disassembly

  Not yet checked against the game running in this emulator.

  What Samus has found is in the cartridge's own RAM, from $6877. Her energy
  is decimal, one digit to each half of $0106 and $0107: tenths, ones, tens,
  and full tanks. The tenths are never shown.

  The engine's loops go over six enemy slots, which the wiki doesn't say."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]
            [nes.inspect.text-table :as text-table]))

(def sha1
  "Metroid (USA), without its header. See nes.rom/rom-hash."
  "fdbfc7871962f72a1ef57e5a7e456164fb93430b")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))

(defn- font [first-tile]
  (assoc (zipmap (iterate inc first-tile) (map str "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
         0xFF " "))

(def letters "The font of the title and password screens." (font 0x00))
(def other-letters "The wiki's second table, for its other font." (font 0xD0))

(text-table/register! {:rom sha1 :name "Letters" :table letters})
(text-table/register! {:rom sha1 :name "Other letters" :table other-letters})

(defn- energy
  "As the game shows it: full tanks, and what's in the one in use."
  [s]
  (let [low (byte-at s 0x0106), high (byte-at s 0x0107)]
    {:full-tanks (bit-shift-right high 4)
     :energy (+ (* 10 (bit-and high 0xF)) (bit-shift-right low 4))}))

(def samus
  [[:energy [:fn energy]]
   [:energy-in-tenths [:bcd-le 0x0106 2]]
   [:missiles [:u8 0x6879]]
   [:firing [:enum 0x010E {0 "beam" 1 "missiles"}]]
   [:doing [:enum 0x0300 {0 "standing" 1 "running" 2 "jumping" 3 "rolled up" 4 "aiming up" 5 "in a door"
                          6 "jumping, aiming up" 7 "dying" 8 "dead" 9 "on an elevator" 20 "appearing"
                          21 "appearing" 22 "appearing" 23 "appearing" 24 "appearing" 255 "starting"}]]
   [:facing [:enum 0x004D {0 "right" 1 "left"}]]
   [:x-in-room [:u8 0x030E]]
   [:y-in-room [:u8 0x030D]]
   [:x-speed [:s8 0x0309]]
   [:y-speed [:s8 0x0308]]
   [:blinking-for [:u8 0x0070]]
   [:without-suit [:bool 0x69B3]]])

(def gear
  [[:items [:bits 0x6878 {:bombs 0 :high-jump 1 :long-beam 2 :screw-attack 3
                          :maru-mari 4 :varia-suit 5 :wave-beam 6 :ice-beam 7}]]
   [:energy-tanks [:u8 0x6877]]
   [:missiles [:u8 0x6879]]
   [:most-missiles [:u8 0x687A]]])

(defn enemies
  "The enemy slots (0-5) in use."
  [s]
  (vec (for [i (range 6)
             :let [slot (* 16 i)
                   status (byte-at s (+ 0x6AF4 slot))]
             :when (pos? status)]
         {:slot i
          :type (byte-at s (+ 0x6B02 slot))
          :x (byte-at s (+ 0x0401 slot))
          :y (byte-at s (+ 0x0400 slot))
          :hit-points (byte-at s (+ 0x040B slot))
          :frozen (= 4 status)
          :tough (bit-test (byte-at s (+ 0x040F slot)) 7)})))

(def world
  [[:area [:enum 0x0074 {0 "Brinstar" 0x10 "Brinstar" 0x11 "Norfair" 0x12 "Kraid's hideout"
                         0x13 "Tourian" 0x14 "Ridley's hideout"}]]
   [:map-x [:u8 0x0050]]
   [:map-y [:u8 0x004F]]
   [:scrolling [:enum 0x0049 {0 "up" 1 "down" 2 "left" 3 "right"}]]
   [:enemies [:fn enemies]]
   [:kraid-statue [:bits 0x687B {:blinking 0 :raised 7}]]
   [:ridley-statue [:bits 0x687C {:blinking 0 :raised 7}]]
   [:mother-brain [:enum 0x0098 {0 "not here" 1 "here" 2 "just hit" 3 "dying" 4 "disappearing" 5 "gone"
                                 6 "time bomb set" 7 "time bomb exploded" 8 "arriving" 9 "already dead"
                                 10 "already dead"}]]
   [:mother-brain-hits [:u8 0x0099]]
   [:mode [:enum 0x001D {0 "playing" 1 "title or password"}]]
   [:running [:enum 0x001E {3 "playing" 5 "paused"}]]
   [:age [:struct 0x687D [:low :u8 :middle :u8 :high :u8]]]
   [:buttons-held [:bits 0x0014 {:right 0 :left 1 :down 2 :up 3 :start 4 :select 5 :b 6 :a 7}]]
   [:frame-counter [:u8 0x002D]]
   [:text-on-screen [:screen-text letters]]])

(lens/game! sha1 "Metroid (USA)")
(lens/register! {:rom sha1 :name "Samus" :fields samus
                 :doc "Energy, missiles, where Samus is and what she's doing. The energy to edit is in tenths: 990 is 99, and 1990 is that and a full tank."})
(lens/register! {:rom sha1 :name "Gear" :fields gear
                 :doc "Everything Samus has found. Tick a box to give her something."})
(lens/register! {:rom sha1 :name "World" :fields world
                 :doc "Where on the map Samus is, the enemies around her, the bosses' statues and Mother Brain (32 hits)."})
