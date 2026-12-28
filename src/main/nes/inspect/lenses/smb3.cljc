(ns nes.inspect.lenses.smb3
  "Lenses for Super Mario Bros. 3 (USA), Nintendo, 1990.

  Addresses from the Data Crystal wiki (content under the GNU Free
  Documentation License 1.2), and from Southbird's commented disassembly,
  which has much more:
  - https://datacrystal.tcrf.net/wiki/Super_Mario_Bros._3/RAM_map
  - https://datacrystal.tcrf.net/wiki/Super_Mario_Bros._3/TBL (the fonts)
  - https://github.com/captainsouthbird/smb3

  The objects have been checked against the game (Rev 1) running in this
  emulator; the rest not yet. Both US versions get the lenses.

  Things to know:
  - From the disassembly, not on the wiki: the high bytes of positions,
    the coins, and the eight object slots ($0661 what each is up to, $0671
    what it is).
  - Change what Mario is wearing with :change-into, not :wearing. The game
    does the change itself then, new tiles and all. It takes a number one
    more than :wearing's, and goes back to 0.
  - On the map, $0075-$00F3 mean other things (Mario's place on the map,
    not in a level), so the Mario and Objects lenses only make sense in
    a level.
  - The score is a 3-byte number, highest byte first, without the 0 at the
    end that's always on the screen.
  - Lives, coins, items and cards are kept twice, for Mario and Luigi."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]
            [nes.inspect.text-table :as text-table]))

(def sha1
  "Super Mario Bros. 3 (USA), without its header. See nes.rom/rom-hash."
  "a611b90b4833b20a364bf06ee3be3b9093ea4df9")

(def rev-1-sha1
  "Super Mario Bros. 3 (USA) (Rev 1), without its header."
  "bb894d104c796f69ba16587eb66c0275f5c2fc02")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))

;; ---------------------------------------------------------------------------
;; Text tables. The font is spread around the tiles, a few here and there.

(defn- run-of
  "The characters of `text` for bytes `from`, `from` + 1 ..."
  [from text]
  (zipmap (iterate inc from) (map str text)))

(def letters
  "Most of the game's words: Toad's, the king's, the letters from the princess."
  (merge (run-of 0xB0 "ABCDEFGHIJKLMNOPQRSTUVWXYZ")
         (run-of 0xD0 "abcdefghijklmnop")
         (run-of 0xCA "qrstuv")
         {0x81 "w" 0x88 "x" 0x8C "y" 0x8F "z" 0x9A "," 0xE9 "." 0xAB "'" 0xEA "!" 0xEB "?" 0xFE " "}))

(def ending-letters
  "The words at the very end."
  (merge (run-of 0xE0 "ABCDEF") (run-of 0xE8 "GHIJ") (run-of 0xF0 "KLMNOP") (run-of 0xEE "QR")
         (run-of 0xF8 "STUV") (run-of 0x76 "0123456789")
         {0xDE "W" 0xFD "X" 0xFE "Y" 0xFF "Z" 0x5C " "}))

;; ---------------------------------------------------------------------------
;; Names for numbers

(def ^:private forms ["small" "big" "fire" "raccoon" "frog" "Tanooki" "Hammer Bro"])
(def ^:private wearing (zipmap (range) forms))
(def ^:private change-into (assoc (zipmap (iterate inc 1) forms) 0 "no change"))

(def item-names
  {0 "nothing" 1 "mushroom" 2 "fire flower" 3 "leaf" 4 "frog suit" 5 "Tanooki suit" 6 "hammer suit"
   7 "cloud" 8 "P-wing" 9 "star" 10 "anchor" 11 "hammer" 12 "whistle" 13 "music box"})

(def ^:private card-names {0 "none" 1 "mushroom" 2 "flower" 3 "star"})

(def object-names
  {0x0B "1-up mushroom" 0x0C "star or suit" 0x0D "mushroom" 0x0E "Koopaling" 0x17 "Spiny Cheep"
   0x18 "Bowser" 0x19 "fire flower" 0x1E "leaf" 0x1F "vine" 0x24 "cloud platform" 0x26 "log"
   0x27 "log" 0x28 "log" 0x29 "Spike" 0x2A "Ptooie" 0x2B "Goomba in a shoe" 0x2C "cloud platform"
   0x2D "Big Bertha" 0x2F "Boo" 0x30 "Hot Foot" 0x31 "Stretch" 0x32 "Stretch, upside down" 0x33 "Nipper"
   0x34 "Toad" 0x35 "Toad House item" 0x36 "log" 0x37 "log" 0x38 "log" 0x39 "Nipper, hopping"
   0x3A "donut lift" 0x3B "Cheep Cheep, charging" 0x3C "log, falling" 0x3D "Nipper, fire-breathing"
   0x3E "log, floating" 0x3F "Dry Bones" 0x40 "Buster Beetle" 0x41 "end of level card"
   0x42 "Cheep Cheep, hopping" 0x43 "Cheep Cheep, hopping" 0x44 "log, falling" 0x45 "Hot Foot"
   0x46 "Piranha Plant with a spiked ball" 0x48 "tiny Cheep Cheep" 0x4A "Boom Boom's ball"
   0x4B "Boom Boom, jumping" 0x4C "Boom Boom, flying" 0x4F "Chain Chomp, loose" 0x50 "Bob-omb, about to go off"
   0x51 "two Roto-Discs" 0x52 "treasure box" 0x53 "Podoboo, from above" 0x54 "donut lift" 0x55 "Bob-omb"
   0x56 "Piranha Plant, sideways" 0x57 "Piranha Plant, sideways" 0x58 "Fire Chomp" 0x59 "Fire Snake"
   0x5A "Roto-Disc" 0x5B "Roto-Disc" 0x5C "ice block" 0x5D "tornado" 0x5E "two Roto-Discs"
   0x5F "two Roto-Discs" 0x60 "two Roto-Discs" 0x61 "Blooper with babies" 0x62 "Blooper"
   0x63 "Big Bertha with a baby" 0x64 "Cheep Cheep" 0x65 "current, up" 0x66 "current, down"
   0x67 "Lava Lotus" 0x68 "Buzzy Beetle, on the ceiling" 0x69 "Spiny, on the ceiling"
   0x6A "Blooper with babies" 0x6B "Micro-Goomba in a brick" 0x6C "green Koopa" 0x6D "red Koopa"
   0x6E "green Koopa, hopping" 0x6F "red Koopa, flying" 0x70 "Buzzy Beetle" 0x71 "Spiny" 0x72 "Goomba"
   0x73 "flying Goomba" 0x74 "flying Goomba with Micro-Goombas" 0x75 "boss's attack" 0x76 "Cheep Cheep, jumping"
   0x77 "green Cheep Cheep" 0x78 "Bullet Bill" 0x79 "Bullet Bill, homing" 0x7A "giant green Koopa"
   0x7B "giant red Koopa" 0x7C "giant Goomba" 0x7D "giant green Piranha Plant" 0x7E "giant Koopa, hopping"
   0x7F "giant red Piranha Plant" 0x80 "green Koopa, flying" 0x81 "Hammer Bro" 0x82 "Boomerang Bro"
   0x83 "Lakitu" 0x84 "Spiny egg" 0x85 "Spiny egg, rolling" 0x86 "Sledge Bro" 0x87 "Fire Bro"
   0x88 "orange Cheep Cheep" 0x89 "Chain Chomp" 0x8A "Thwomp" 0x8B "Thwomp, sideways" 0x8C "Thwomp, sideways"
   0x8D "Thwomp, up and down" 0x8E "Thwomp, diagonal" 0x8F "Thwomp, diagonal" 0x90 "tilting platform"
   0x91 "turning platform" 0x92 "turning platform" 0x93 "turning platform" 0x94 "giant ? block"
   0x95 "giant ? block" 0x96 "giant ? block" 0x97 "giant ? block" 0x98 "giant ? block" 0x99 "giant ? block"
   0x9A "giant ? block" 0x9D "fire jet" 0x9E "Podoboo" 0x9F "Para-Beetle" 0xA0 "green Piranha Plant"
   0xA1 "green Piranha Plant, upside down" 0xA2 "red Piranha Plant" 0xA3 "red Piranha Plant, upside down"
   0xA4 "green Venus Fire Trap" 0xA5 "green Venus Fire Trap, upside down" 0xA6 "red Venus Fire Trap"
   0xA7 "red Venus Fire Trap, upside down" 0xA8 "arrow lift" 0xA9 "arrow lift" 0xAA "airship propeller"
   0xAC "fire jet" 0xAD "Rocky Wrench" 0xAE "bolt lift" 0xAF "angry sun" 0xB0 "giant cannonball"
   0xB1 "fire jet" 0xB2 "fire jet"})

(def ^:private object-states
  {1 "starting" 2 "going about its business" 3 "in its shell" 4 "carried" 5 "kicked" 6 "knocked out"
   7 "squashed" 8 "gone in a puff"})

;; ---------------------------------------------------------------------------
;; The lenses

(defn- place [s high low] (+ (* 256 (byte-at s high)) (byte-at s low)))

(def mario
  [[:wearing [:enum 0x00ED wearing]]
   [:change-into [:enum 0x0578 change-into]]
   [:in-a-shoe [:bool 0x0577]]
   [:power-meter [:u8 0x03DD]]
   [:can-fly-for [:u8 0x056E]]
   [:star-timer [:u8 0x0553]]
   [:hurt-timer [:u8 0x0552]]
   [:statue-timer [:u8 0x057A]]
   [:x-in-level [:fn #(place % 0x0075 0x0090)]]
   [:y-in-level [:fn #(place % 0x0087 0x00A2)]]
   [:x-speed [:s8 0x00BD]]
   [:y-speed [:s8 0x00CF]]
   [:facing [:enum 0x00EF {0 "left" 0x40 "right"}]]
   [:in-the-air [:bool 0x00D8]]
   [:ducking [:bool 0x056F]]
   [:climbing [:bool 0x056B]]
   [:carrying [:bool 0x06A4]]
   [:dying [:enum 0x00F1 {0 "no" 1 "yes" 2 "fell" 3 "out of time"}]]])

(defn- score
  "$0715, as it's shown: with a 0 on the end."
  [s]
  (* 10 (+ (* 65536 (byte-at s 0x0715)) (* 256 (byte-at s 0x0716)) (byte-at s 0x0717))))

(def game
  [[:world [:fn #(inc (byte-at % 0x0727))]]
   [:world-byte [:u8 0x0727]]
   [:playing-now [:enum 0x0726 {0 "Mario" 1 "Luigi"}]]
   [:score [:fn score]]
   [:time [:digits 0x05EE 3]]
   [:clock-stopped [:bool 0x05F3]]
   [:p-switch-timer [:u8 0x0567]]
   [:hits-in-a-row [:u8 0x05F4]]
   [:coins-this-level [:u8 0x7967]]
   [:kind-of-level [:enum 0x070A {0 "the map" 1 "plains" 2 "fortress" 3 "hills" 4 "sky" 5 "Piranha Plants" 6 "water"
                                  8 "pipes" 9 "desert" 10 "airship" 11 "giant" 12 "ice" 13 "clouds" 14 "underground"}]]
   [:screens-in-level [:u8 0x0022]]
   [:scrolled-to [:fn #(place % 0x0012 0x00FD)]]
   [:paused [:bool 0x0376]]
   [:buttons-held [:bits 0x0017 {:right 0 :left 1 :down 2 :up 3 :start 4 :select 5 :b 6 :a 7}]]
   [:frame-counter [:u8 0x0015]]
   [:words-on-screen [:screen-text letters]]])

(defn- belongings [lives map-power items]
  [[:lives [:u8 lives]]
   [:coins [:u8 (+ items 34)]]
   [:starts-levels-as [:enum map-power (assoc wearing 7 "on a cloud" 8 "with a P-wing" 9 "with a star")]]
   [:cards [:array (+ items 28) 3 [:enum card-names]]]
   [:items [:array items 28 [:enum item-names]]]])

(def marios-things (belongings 0x0736 0x0746 0x7D80))
(def luigis-things (belongings 0x0737 0x0747 0x7DA3))

(defn objects-in-use
  "The object slots (0-7) in use."
  [s]
  (vec (for [i (range 8)
             :let [state (byte-at s (+ 0x0661 i))
                   type (byte-at s (+ 0x0671 i))]
             :when (pos? state)]
         {:slot i
          :type (object-names type type)
          :doing (object-states state state)
          :x-in-level (place s (+ 0x0076 i) (+ 0x0091 i))
          :y-in-level (place s (+ 0x0088 i) (+ 0x00A3 i))})))

(def objects
  [[:objects [:fn objects-in-use]]
   [:types [:array 0x0671 8 [:enum object-names]]]
   ;; only the first five slots have one
   [:boss-hits [:array 0x7CF6 5 :u8]]])

(def ^:private boxes
  "What each kind of object covers, where it isn't 16 x 16 from its place:
  measured by putting one of each in the game and looking at its sprites.
  (The game has sizes of its own, but only roughly, to tell what's off the
  screen.)"
  (into {}
        (for [[box kinds]
              [[[0 0 8 16] [0x30 0x45]]                                       ; Hot Foot
               [[0 0 16 32] [0x34 0x46 0xA0 0xA1 0xA2 0xA3 0xA4 0xA5 0xA6 0xA7]] ; Toad, plants in pipes
               [[0 -15 16 32] [0x3F 0x6C 0x6D 0x6E 0x6F 0x80 0x83]]           ; Koopas, Dry Bones, Lakitu: heads above
               [[-2 -9 20 26] [0x73 0x74]]                                    ; Goombas with wings
               [[0 7 16 32] [0x2A]]                                           ; Ptooie
               [[0 8 16 32] [0x81 0x82 0x87]]                                 ; Hammer Bros and the like
               [[0 0 24 16] [0x56 0x57]]                                      ; plants, sideways
               [[0 0 24 32] [0x2D 0x63 0x67 0x7D 0x7F 0x86 0x8A 0x8B 0x8C 0x8D 0x8E 0x8F]] ; Bertha, Thwomp...
               [[0 0 24 40] [0x7A 0x7B 0x7E]]                                 ; giant Koopas
               [[0 8 24 32] [0x7C]]                                           ; giant Goomba
               [[0 0 32 16] [0xA8 0xA9 0xAE]]                                 ; arrow and bolt lifts
               [[0 0 32 32] [0x4B 0x4C 0x94 0x95 0x96 0x97 0x98 0x99 0x9A 0xAF 0xB0]] ; Boom Boom, giant blocks, the sun
               [[-5 0 30 32] [0x0E]]                                          ; Koopaling
               [[0 0 32 48] [0x18]]                                           ; Bowser
               [[0 0 48 16] [0x24 0x26 0x27 0x28 0x2C 0x36 0x37 0x38 0x3A 0x3C 0x3E 0x44 0xAC 0xB1]] ; platforms, flames
               [[-24 0 56 16] [0x90 0x91 0x92 0x93]]                          ; platforms that turn, when level
               [[0 0 16 48] [0xB2]] [[0 -15 16 48] [0x9D]]                    ; flames, down and up
               [[0 -8 8 32] [0xAA]]                                           ; propeller
               [[-12 8 48 76] [0x5D]]]                                        ; tornado
              kind kinds]
          [kind box])))

(def eight-slots
  "Where to find the objects, for nes.inspect.objects. The tables are from the
  disassembly, where most are called Objects_something. The last three slots
  are for simpler things, and do without some."
  {:slots 8
   :in-use 0x0661
   :type [0x0671 object-names]
   :x {:low 0x0091 :high 0x0076}
   :y {:low 0x00A3 :high 0x0088}
   :camera {:x {:low 0x00FD :high 0x0012} :y {:low 0x0543 :high 0x0542}}
   ;; Which kind of screen is drawn (none while a level loads), which tiles (0
   ;; is the map), and whether it's on the way back to the map
   :playing [[0x0100 #{0x80 0xA0 0xC0}] [0x070A (set (range 1 16))] [0x0014 #{0}]]
   ;; Where the level's layout is, and its first one's if it's through a pipe
   :level [0x7EB9 0x7EBA 0x0061 0x0062]
   :clock [0x0015]
   ;; While Mario is dying, in a pipe, losing his suit or his star, growing or shrinking
   :stops (vec (for [addr [0x00F1 0x0571 0x0554 0x0555 0x0551]] [addr (set (range 1 256)) 0]))
   :box [0 0 16 16]
   :boxes [[0x0671 boxes]]
   :bytes [0x0661 0x0671 0x0659                           ; state, type, which of the level's it is
           0x0076 0x0091 0x074E 0x00BE                    ; across: page, place, fraction, speed
           0x0088 0x00A3 0x0760 0x00D0                    ; down: the same
           0x00AC 0x00B5 0x0651 0x0681                    ; where on the screen, and what's off it
           0x00D9 0x0669 0x0679 0x7FE7 0x0768             ; touching, picture, flipped, colors
           0x0518 0x0520 [0x06A6 5] [0x06AB 5]            ; timers
           0x0689 0x0691 [0x7FD0 5] [0x007F 5] 0x009A     ; what each kind keeps for itself
           [0x0770 5] 0x0421 [0x00C6 7]
           [0x7CC8 5] [0x7CCD 5] [0x7CD2 5] [0x7CD7 5] [0x7CDC 5]
           [0x0775 5] [0x077A 5] [0x07B5 5]               ; where it's heading, the slope it's on
           [0x06B7 5] 0x06EB 0x7FDF [0x7A49 6] [0x7A4F 6] ; in water, in quicksand
           0x0796 [0x7CF6 5] [0x05F5 5]                   ; hitting, hits taken, a shell's score
           0x7FEF 0x7FF7]})                               ; giant

(doseq [[rom title] {sha1 "Super Mario Bros. 3 (USA)", rev-1-sha1 "Super Mario Bros. 3 (USA) (Rev 1)"}]
  (lens/game! rom title)
  (text-table/register! {:rom rom :name "Words" :table letters})
  (text-table/register! {:rom rom :name "The ending" :table ending-letters})
  (lens/register! {:rom rom :name "Mario" :fields mario
                   :doc "Mario (or Luigi) in a level. Pick a suit in change-into. As a raccoon or Tanooki, set can-fly-for to 255 to fly for as long as you like, as a P-wing does."})
  (lens/register! {:rom rom :name "Game" :fields game
                   :doc "World, score, time, and what kind of level this is."})
  (lens/register! {:rom rom :name "Mario's things" :fields marios-things
                   :doc "Mario's lives, coins, cards, and the 28 items in the box on the map. Give him a whistle."})
  (lens/register! {:rom rom :name "Luigi's things" :fields luigis-things
                   :doc "The same for Luigi, in a two-player game."})
  (lens/register! {:rom rom :name "Objects" :fields objects :objects eight-slots
                   :doc "The eight slots for enemies, power-ups and platforms in a level."}))
