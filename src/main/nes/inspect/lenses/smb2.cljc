(ns nes.inspect.lenses.smb2
  "Lenses for Super Mario Bros. 2 (USA), Nintendo, 1988.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), checked against Xkeeper's commented
  disassembly:
  - https://datacrystal.tcrf.net/wiki/Super_Mario_Bros._2_(NES)/RAM_map
  - https://github.com/Xkeeper0/smb2

  The things have been checked against the game (Rev 1) running in this
  emulator; the rest not yet. Both US versions get the lenses.

  From the disassembly:
  - Everything but the player is in one of nine slots: enemies, but also
    vegetables, keys, potions, doors and mushrooms.
  - Health is 15 for one heart, and 16 more for each one after it.
  - The game counts the life being played among the lives. The number on
    screen is one less.
  - Levels are numbered in a row: 0 is 1-1, 3 is 2-1, 19 is 7-2."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]))

(def sha1
  "Super Mario Bros. 2 (USA), without its header. See nes.rom/rom-hash."
  "43ac7c7aaf1846ead7b544302bb9131e4964fd32")

(def rev-1-sha1
  "Super Mario Bros. 2 (USA) (Rev 1), without its header."
  "ff5bcacf7417b4de1c49f9e54c2905d91391455b")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))
(defn- place [s high low] (+ (* 256 (byte-at s high)) (byte-at s low)))

(def ^:private character-names {0 "Mario" 1 "the princess" 2 "Toad" 3 "Luigi"})

(def ^:private level-names
  "Three levels to a world, but the last world has two."
  (zipmap (range) (for [world (range 1 8), level (range 1 (if (= world 7) 3 4))]
                    (str world "-" level))))

(def thing-names
  {0x00 "heart" 0x01 "red Shyguy" 0x02 "Tweeter" 0x03 "pink Shyguy" 0x04 "Porcupo" 0x05 "red Snifit"
   0x06 "grey Snifit" 0x07 "pink Snifit" 0x08 "Ostro" 0x09 "Bob-omb" 0x0A "Albatoss with a Bob-omb"
   0x0B "Albatoss" 0x0C "Albatoss" 0x0D "Ninji, running" 0x0E "Ninji, jumping" 0x0F "Beezo, diving"
   0x10 "Beezo" 0x11 "Wart's bubble" 0x12 "Pidgit" 0x13 "Trouter" 0x14 "Hoopstar" 0x15 "jar of Shyguys"
   0x16 "jar of Bob-ombs" 0x17 "Phanto" 0x18 "Cobrat in a jar" 0x19 "Cobrat in the sand" 0x1A "Pokey"
   0x1B "bullet" 0x1C "Birdo" 0x1D "Mouser" 0x1E "egg" 0x1F "Tryclyde" 0x20 "fireball" 0x21 "Clawgrip"
   0x22 "Clawgrip's rock" 0x23 "Panser" 0x24 "Panser, walking" 0x25 "Panser" 0x26 "Autobomb"
   0x27 "Autobomb's fire" 0x28 "whale spout" 0x29 "Flurry" 0x2A "Fryguy" 0x2B "small Fryguy" 0x2C "Wart"
   0x2D "Hawkmouth, as a boss" 0x2E "Spark" 0x2F "Spark" 0x30 "Spark" 0x31 "Spark" 0x32 "small vegetable"
   0x33 "large vegetable" 0x34 "vegetable in Wart's room" 0x35 "shell" 0x36 "coin" 0x37 "bomb" 0x38 "rocket"
   0x39 "mushroom block" 0x3A "POW block" 0x3B "falling logs" 0x3C "subspace door" 0x3D "key" 0x3E "potion"
   0x3F "mushroom" 0x40 "1-up mushroom" 0x41 "flying carpet" 0x42 "Hawkmouth" 0x43 "Hawkmouth"
   0x44 "crystal ball" 0x45 "star" 0x46 "stopwatch" 0x4A "vegetable thrower"
   0x5C "Birdo, as a boss" 0x5D "Mouser, as a boss" 0x5F "Tryclyde, as a boss" 0x61 "Clawgrip, as a boss"
   0x6A "Fryguy, as a boss" 0x6C "Wart, as a boss"})

(def ^:private thing-states
  {1 "about" 2 "dead" 3 "block, fizzling out" 4 "exploding" 5 "puff of smoke" 6 "sand" 7 "sinking"})

(def player
  [[:playing-as [:enum 0x008F character-names]]
   [:health [:enum 0x04C2 {0x0F "1 heart" 0x1F "2 hearts" 0x2F "3 hearts" 0x3F "4 hearts"}]]
   [:health-can-be [:enum 0x04C3 {0 "2 hearts" 1 "3 hearts" 2 "4 hearts"}]]
   [:lives-with-this-one [:u8 0x04ED]]
   [:star-timer [:u8 0x04E0]]
   [:hurt-timer [:u8 0x0085]]
   [:x-in-level [:fn #(place % 0x0014 0x0028)]]
   [:y-in-level [:fn #(place % 0x001E 0x0032)]]
   [:x-speed [:s8 0x003C]]
   [:y-speed [:s8 0x0046]]
   [:facing [:enum 0x009D {0 "left" 1 "right"}]]
   [:in-the-air [:bool 0x0099]]
   [:ducking [:bool 0x009A]]
   [:carrying [:bool 0x009C]]
   [:small [:bool 0x06F6]]
   [:doing [:enum 0x0050 {0 "playing" 1 "climbing" 2 "picking up" 3 "climbing out of the area" 4 "going down a jar"
                          5 "coming out of a jar" 6 "going into Hawkmouth" 7 "dying" 8 "growing or shrinking"}]]
   [:crouch-jump-charge [:u8 0x04CA]]
   [:float-time-left [:u8 0x04C9]]])

(def game
  [[:level [:enum 0x0531 level-names]]
   [:area [:u8 0x0532]]
   [:world [:fn #(inc (byte-at % 0x0635))]]
   [:continues [:u8 0x05C5]]
   [:coins [:u8 0x062B]]
   [:cherries [:u8 0x062A]]
   [:big-vegetables-pulled [:u8 0x062C]]
   [:enemies-beaten-for-a-heart [:u8 0x04AD]]
   [:mushroom-1-found [:bool 0x04FB]]
   [:mushroom-2-found [:bool 0x04FC]]
   [:one-up-found [:bool 0x0620]]
   [:where [:enum 0x0628 {0 "the level" 1 "in a jar" 2 "subspace"}]]
   [:subspace-timer [:u8 0x04B7]]
   [:stopwatch-timer [:u8 0x04FF]]
   [:key-used [:bool 0x04B0]]
   [:levels-finished-as [:struct 0x062D [:mario :u8 :princess :u8 :toad :u8 :luigi :u8]]]
   [:mode [:enum 0x04EC {0 "playing" 1 "title card" 2 "game over" 3 "bonus chance" 4 "warp"}]]
   [:buttons-held [:bits 0x00F7 {:right 0 :left 1 :down 2 :up 3 :start 4 :select 5 :b 6 :a 7}]]
   [:frame-counter [:u8 0x0010]]])

(defn things-in-use
  "The slots (0-8) in use."
  [s]
  (vec (for [i (range 9)
             :let [state (byte-at s (+ 0x0051 i))
                   type (byte-at s (+ 0x0090 i))]
             :when (pos? state)]
         {:slot i
          :type (thing-names type type)
          :state (thing-states state state)
          :x-in-level (place s (+ 0x0015 i) (+ 0x0029 i))
          :y-in-level (place s (+ 0x001F i) (+ 0x0033 i))
          :hits-left (byte-at s (+ 0x0465 i))})))

(def things
  [[:things [:fn things-in-use]]
   [:types [:array 0x0090 9 [:enum thing-names]]]
   [:hits-left [:array 0x0465 9 :u8]]])

(def ^:private boxes
  "What each kind of thing covers, where it isn't 16 x 16 from its place:
  measured by putting one of each in the game and looking at its sprites."
  (into {}
        (for [[box kinds]
              [[[0 0 8 16] [0x00]]                                ; heart
               [[0 0 16 32] [0x08 0x18 0x19 0x1C 0x3C 0x5C]]      ; Ostro, Cobrat, Birdo, door
               [[0 0 32 16] [0x0B 0x0C 0x3B 0x41]]                ; Albatoss, logs, carpet
               [[0 0 32 32] [0x0A 0x21 0x61]]                     ; Albatoss with a Bob-omb, Clawgrip
               [[-7 0 32 28] [0x12]]                              ; Pidgit and his carpet
               [[0 0 24 32] [0x1D 0x5D]]                          ; Mouser
               [[-16 0 32 48] [0x1F 0x5F]]                        ; Tryclyde
               [[-16 0 32 32] [0x2A 0x6A]]                        ; Fryguy
               [[0 0 40 48] [0x2C 0x6C]]                          ; Wart
               [[0 0 16 48] [0x2D 0x42 0x43]]]                    ; Hawkmouth
              kind kinds]
          [kind box])))

(def nine-slots
  "Where to find the things, for nes.inspect.objects. The tables are from the
  disassembly, where most are called Object_something or Enemy_something."
  {:slots 9
   :in-use 0x0051
   :type [0x0090 thing-names]
   :x {:low 0x0029 :high 0x0015}
   :y {:low 0x0033 :high 0x001F}
   :camera {:x {:low 0x04C0 :high 0x04BE} :y {:low 0x00CB :high 0x00CA}}
   :playing [[0x04AE #{1}] [0x0627 #{0}]]            ; the area's ready, and we aren't leaving it
   :clock [0x0010]
   ;; While the screen scrolls up or down, and while the player grows or shrinks
   :stops [[0x00D8 #{4 5 6 7} 0] [0x0050 #{8} 0]]
   :level [0x0531 0x0532 0x0628]                     ; level, area, and whether it's subspace or a jar
   :box [0 0 16 16]
   :boxes [[0x0090 boxes]]
   :bytes [0x0051 0x0090 0x0441                      ; state, type, which of the area's it is
           0x0015 0x0029 0x0408 0x003D 0x04CC        ; across: page, place, fraction, speed, push
           0x001F 0x0033 0x0412 0x0047 0x04D6        ; down: the same
           0x005B 0x006F 0x0489 0x046E 0x0492        ; touching, direction, hit box, how it behaves
           0x0065 0x009F                             ; drawing
           [0x0086 8] 0x0453 0x042F 0x0438 0x044A 0x045C   ; timers: throwing, stunned, shaking, flashing
           0x0465 0x00A8 0x041C 0x04A4               ; hits left, being carried, held still
           0x0079 0x00B1 0x0477 0x0480 0x049B]})     ; what each kind keeps for itself

(doseq [[rom title] {sha1 "Super Mario Bros. 2 (USA)", rev-1-sha1 "Super Mario Bros. 2 (USA) (Rev 1)"}]
  (lens/game! rom title)
  (lens/register! {:rom rom :name "Player" :fields player
                   :doc "Who you are, your hearts and lives, and what you're doing. Set the star timer and nothing can touch you for a while."})
  (lens/register! {:rom rom :name "Game" :fields game
                   :doc "The level, coins, cherries and mushrooms, and the timers for subspace and the stopwatch."})
  (lens/register! {:rom rom :name "Things" :fields things :objects nine-slots
                   :doc "The nine slots for enemies, vegetables, keys, potions and doors."}))
