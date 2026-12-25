(ns nes.inspect.lenses.megaman3
  "Lenses for Mega Man 3 (USA), Capcom, 1990.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), checked against how they're used in a
  disassembly:
  - https://datacrystal.tcrf.net/wiki/Mega_Man_3_(NES)/RAM_map
  - https://github.com/refreshing-lemonade/megaman3-disassembly

  Not yet checked against the game running in this emulator.

  From the disassembly:
  - Energy, for Mega Man and for each weapon, is in the low five bits of
    a byte: 28 is full. The top bit means he has the weapon. So a full bar
    is 28 + 128 = 156, and that's the number to type in.
  - Lives are decimal: $10 means ten.
  - An enemy's energy is also in the low five bits. The top three say it
    has just been hit and can't be again yet.
  - Everything that moves is in one of 32 slots. Slot 0 is Mega Man."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]))

(def sha1
  "Mega Man 3 (USA), without its header. See nes.rom/rom-hash."
  "6780b3fcc547c013ee45afac6bb30c6fc6d8b46e")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))
(defn- place [s high low] (+ (* 256 (byte-at s high)) (byte-at s low)))
(defn- energy [addr] [:fn #(bit-and 0x1F (byte-at % addr))])

(def weapon-names
  "In the order the game keeps them: a weapon, then one of Rush's shapes."
  ["Mega Buster" "Gemini Laser" "Needle Cannon" "Hard Knuckle" "Magnet Missile" "Top Spin" "Search Snake"
   "Rush Coil" "Spark Shock" "Rush Marine" "Shadow Blade" "Rush Jet"])

(def ^:private stages
  (merge (zipmap (range) ["Needle Man" "Magnet Man" "Gemini Man" "Hard Man" "Top Man" "Snake Man" "Spark Man"
                          "Shadow Man" "Needle Man, Doc Robot" "Gemini Man, Doc Robot" "Spark Man, Doc Robot"
                          "Shadow Man, Doc Robot" "Wily's castle 1" "Wily's castle 2" "Wily's castle 3"
                          "Wily's castle 4" "Wily's castle 5" "Wily's castle 6"])
         {0x14 "the ending" 0x16 "Dr. Light's lab"}))

;; A speed's two halves are in different tables, so it can't be read as one
;; :u8.8 field
(defn- speed [s whole-addr fraction-addr]
  (/ (+ (* 256 (byte-at s whole-addr)) (byte-at s fraction-addr)) 256.0))

(def mega-man
  [[:energy (energy 0x00A2)]
   [:energy-byte [:u8 0x00A2]]
   [:lives [:bcd 0x00AE 1]]
   [:energy-tanks [:u8 0x00AF]]
   [:weapon [:enum 0x00A0 (zipmap (range) weapon-names)]]
   [:x-in-stage [:fn #(place % 0x0380 0x0360)]]
   [:y [:u8 0x03C0]]
   [:x-speed [:fn #(speed % 0x0420 0x0400)]]])

(defn weapons-held
  "Each weapon: does he have it, and how much energy is left in it."
  [s]
  (vec (map-indexed (fn [i nm]
                      (let [b (byte-at s (+ 0x00A2 i))]
                        {:weapon nm :has-it (or (zero? i) (bit-test b 7)) :energy (bit-and b 0x1F)}))
                    weapon-names)))

(def weapons
  (into [[:weapons [:fn #(subvec (weapons-held %) 1)]]]
        (map-indexed (fn [i k] [k [:u8 (+ 0x00A3 i)]])
                     [:gemini-laser :needle-cannon :hard-knuckle :magnet-missile :top-spin :search-snake
                      :rush-coil :spark-shock :rush-marine :shadow-blade :rush-jet])))

(def stage
  [[:stage [:enum 0x0022 stages]]
   ;; the eight robot masters fought again in Wily's castle 4
   [:beaten-again [:bits 0x006E {:needle 0 :magnet 1 :gemini 2 :hard 3 :top 4 :snake 5 :spark 6 :shadow 7}]]
   [:screen [:u8 0x00F9]]])

(defn objects-in-use
  "The slots with something in them, after Mega Man's own."
  [s]
  (vec (for [i (range 1 32)
             :let [flags (byte-at s (+ 0x0300 i))]
             :when (bit-test flags 7)]
         {:slot i
          :type (byte-at s (+ 0x0320 i))
          :boss (bit-test flags 6)
          :x-in-stage (place s (+ 0x0380 i) (+ 0x0360 i))
          :y (byte-at s (+ 0x03C0 i))
          :energy (bit-and 0x1F (byte-at s (+ 0x04E0 i)))})))

(def objects [[:objects [:fn objects-in-use]]])

(lens/game! sha1 "Mega Man 3 (USA)")
(lens/register! {:rom sha1 :name "Mega Man" :fields mega-man
                 :doc "Energy (28 is full), lives, tanks, and which weapon he's using. To fill his energy, set energy-byte to 156."})
(lens/register! {:rom sha1 :name "Weapons" :fields weapons
                 :doc "Every weapon and its energy. Set one to 156 to give it to him, full."})
(lens/register! {:rom sha1 :name "Stage" :fields stage
                 :doc "Which stage this is."})
(lens/register! {:rom sha1 :name "Objects" :fields objects
                 :doc "The 31 slots after Mega Man's, for shots, enemies and items."})
