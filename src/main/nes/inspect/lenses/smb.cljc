(ns nes.inspect.lenses.smb
  "Lenses for Super Mario Bros. (World), Nintendo, 1985.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), checked against doppelganger's
  commented disassembly of the game:
  - https://datacrystal.tcrf.net/wiki/Super_Mario_Bros./RAM_map
  - https://datacrystal.tcrf.net/wiki/Super_Mario_Bros./TBL (the font)
  - https://gist.github.com/1wErt3r/4048722 (the disassembly)

  The enemies' places have been checked against the game running in this
  emulator; the rest not yet.

  Where the two disagree, this follows the disassembly:
  - The level number on screen (the 2 in 1-2) is $075C. $0760, which the
    wiki calls the level, counts areas: the short walk into the pipe at the
    start of 1-2 is an area of its own.
  - There are six enemy slots, not five. Power-ups go in the sixth.
  - Enemy $0F is the red flying Koopa.

  The game keeps numbers for the screen one digit to a byte. Scores leave
  out the last digit, which is always 0."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]
            [nes.inspect.text-table :as text-table]))

(def sha1
  "Super Mario Bros. (World), without its header. See nes.rom/rom-hash."
  "facee9c577a5262dbe33ac4930bb0b58c8c037f7")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))

(def letters
  "The game's font: digits, capitals and a few signs."
  (merge (zipmap (range) (map str "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
         {0x24 " " 0x28 "-" 0x29 "×" 0x2B "!" 0xCF "©"}))

(text-table/register! {:rom sha1 :name "Letters" :table letters})

(def enemy-names
  {0x00 "green Koopa" 0x01 "red Koopa" 0x02 "Buzzy Beetle" 0x03 "red Koopa" 0x04 "green Koopa"
   0x05 "Hammer Bro" 0x06 "Goomba" 0x07 "Blooper" 0x08 "Bullet Bill" 0x0A "grey Cheep Cheep"
   0x0B "red Cheep Cheep" 0x0C "Podoboo" 0x0D "Piranha Plant" 0x0E "green Koopa, hopping"
   0x0F "red Koopa, flying" 0x10 "green Koopa, flying" 0x11 "Lakitu" 0x12 "Spiny"
   0x14 "flying Cheep Cheep" 0x15 "Bowser's flame" 0x16 "fireworks" 0x1B "firebar" 0x1C "firebar"
   0x1D "firebar" 0x1E "firebar" 0x1F "long firebar" 0x24 "lift" 0x25 "lift" 0x26 "lift, vertical"
   0x27 "lift, vertical" 0x28 "lift, horizontal" 0x29 "lift, falls" 0x2A "lift, forward"
   0x2B "half a double lift" 0x2C "half a double lift" 0x2D "Bowser" 0x2E "power-up" 0x2F "vine"
   0x30 "flagpole flag" 0x31 "castle flag" 0x32 "springboard" 0x33 "Bullet Bill cannon"
   0x35 "Toad or the princess"})

(defn- in-level
  "A place in the level: which screen, and how far across it."
  [s page-addr x-addr]
  (+ (* 256 (byte-at s page-addr)) (byte-at s x-addr)))

(def mario
  [[:power [:enum 0x0756 {0 "small" 1 "big" 2 "fiery"}]]
   [:size [:enum 0x0754 {0 "big" 1 "small"}]]
   [:lives-after-this-one [:u8 0x075A]]
   [:x-in-level [:fn #(in-level % 0x006D 0x0086)]]
   [:x [:u8 0x0086]]
   [:y [:u8 0x00CE]]
   [:x-speed [:s8 0x0057]]
   [:y-speed [:s8 0x009F]]
   [:facing [:enum 0x0033 {1 "right" 2 "left"}]]
   [:in-the-air [:enum 0x001D {0 "on the ground" 1 "jumped or swimming" 2 "fell off a ledge" 3 "climbing or on the flagpole"}]]
   [:crouching [:bool 0x0714]]
   [:swimming [:bool 0x0704]]
   [:doing [:enum 0x000E {0 "starting an area" 1 "climbing a vine" 2 "walking into a pipe" 3 "going down a pipe"
                          4 "sliding down the flagpole" 5 "walking to the castle" 6 "losing a life" 7 "arriving"
                          8 "playing" 9 "growing or shrinking" 0x0A "blinking, just hurt" 0x0B "dying"
                          0x0C "turning fiery"}]]
   [:star-timer [:u8 0x079F]]
   [:hurt-timer [:u8 0x079E]]
   [:fireballs-thrown [:u8 0x06CE]]])

(defn- shown-from-one [addr] [:fn #(inc (byte-at % addr))])

(def game
  [[:world (shown-from-one 0x075F)]
   [:level (shown-from-one 0x075C)]
   [:world-byte [:u8 0x075F]]
   [:level-byte [:u8 0x075C]]
   [:area-byte [:u8 0x0760]]
   [:kind-of-area [:enum 0x074E {0 "water" 1 "above ground" 2 "underground" 3 "castle"}]]
   [:score-in-tens [:digits 0x07DD 6]]
   [:top-score-in-tens [:digits 0x07D7 6]]
   [:coins [:u8 0x075E]]
   [:time [:digits 0x07F8 3]]
   [:mode [:enum 0x0770 {0 "title or demo" 1 "playing" 2 "world finished" 3 "game over"}]]
   [:paused [:bits 0x0776 {:paused 0}]]
   [:two-players [:bool 0x077A]]
   [:playing-now [:enum 0x0753 {0 "Mario" 1 "Luigi"}]]
   [:hard-mode [:bool 0x076A]]
   [:screen-left-edge [:fn #(in-level % 0x071A 0x071C)]]
   [:buttons-held [:bits 0x06FC {:right 0 :left 1 :down 2 :up 3 :start 4 :select 5 :b 6 :a 7}]]
   [:frame-counter [:u8 0x0009]]
   [:text-on-screen [:screen-text letters]]])

(defn enemies-in-use
  "The enemy slots (0-5) in use."
  [s]
  (vec (for [i (range 6)
             :when (pos? (byte-at s (+ 0x000F i)))
             :let [type (byte-at s (+ 0x0016 i))]]
         {:slot i
          :type (enemy-names type type)
          :x-in-level (in-level s (+ 0x006E i) (+ 0x0087 i))
          :y (byte-at s (+ 0x00CF i))
          :state (byte-at s (+ 0x001E i))})))

(def enemies
  [[:enemies [:fn enemies-in-use]]
   [:slots-in-use [:array 0x000F 6 :u8]]
   [:types [:array 0x0016 6 [:enum enemy-names]]]
   [:bowser-hit-points [:u8 0x0483]]
   [:power-up [:enum 0x0039 {0 "mushroom" 1 "fire flower" 2 "star" 3 "1-up mushroom"}]]])

(def ^:private boxes
  "What each kind of object covers, where it isn't 16 x 24 from its place:
  measured by putting one of each in the game and looking at its sprites."
  (merge (zipmap [0x02 0x06 0x08 0x0A 0x0B 0x0C 0x12 0x14 0x2E 0x33] (repeat [0 8 16 16]))    ; short ones
         (zipmap [0x1B 0x1C 0x1D 0x1E 0x1F] (repeat [0 0 8 8]))    ; a firebar's middle, as the rest goes round
         (zipmap [0x2B 0x2C] (repeat [0 0 24 8]))                  ; (there's another 128 lower)
         {0x07 [0 3 16 24] 0x15 [0 0 24 8] 0x16 [-4 -4 16 16] 0x2F [0 0 14 48] 0x30 [0 0 16 16] 0x31 [0 0 16 16]}))

(def objects
  "Where to find the six slots, for nes.inspect.objects. The tables are from
  the disassembly, where most are called Enemy_something. Several mean
  different things to different enemies: $0058 is a Goomba's speed, but how
  far round a firebar has got."
  {:slots 6
   :in-use 0x000F
   :type [0x0016 enemy-names]
   :x {:low 0x0087 :high 0x006E}
   :y {:low 0x00CF}
   :camera {:x {:low 0x071C :high 0x071A}}
   :playing [[0x0772 #{3}]]
   :clock [0x0009]
   :stops [[0x0747 (set (range 1 256)) 0]]           ; while Mario grows, shrinks or dies
   :level [0x075F 0x074E 0x074F]                     ; the world, and which of its kind the area is
   :box [0 0 16 24]
   ;; Long lifts are shorter in castles and in the second quest, which the
   ;; number of the box they're bumped into with ($049A) tells apart
   :boxes [[0x0016 boxes]
           [0x049A {5 [0 0 32 8] 6 [0 0 48 8]}]]
   :bytes [0x000F 0x0016 0x001E                      ; in use, type, state
           0x006E 0x0087 0x0401 0x0058 0x0046        ; across: page, place, fraction, speed, direction
           0x00B6 0x00CF 0x0417 0x00A0 0x0434        ; down: page, place, fraction, speed, gravity
           0x0034 0x0388                             ; a firebar's direction and speed
           0x003C 0x03A2                             ; Hammer Bros' jumping and throwing; lifts
           0x03C5 0x0491 0x049A                      ; drawing and bumping into things
           0x078A 0x0796 0x0125]})                   ; timers, and a shell's score so far

(lens/game! sha1 "Super Mario Bros. (World)")
(lens/register! {:rom sha1 :name "Mario" :fields mario
                 :doc "Mario (or Luigi): his size and power, where he is, how fast he's going. Set the star timer and nothing can touch him for a while."})
(lens/register! {:rom sha1 :name "Game" :fields game
                 :doc "World, level, score, coins and time. The world and level bytes count from 0, and a new one takes effect at the next level."})
(lens/register! {:rom sha1 :name "Enemies" :fields enemies :objects objects
                 :doc "The six slots for enemies, lifts and power-ups. That's all the game can have moving at once."})
