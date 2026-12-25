(ns nes.inspect.lenses.ninja-gaiden
  "Lenses for Ninja Gaiden (USA), Tecmo, 1989.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), TASVideos' page on the game, and a
  commented disassembly. All three agree on the ones here:
  - https://datacrystal.tcrf.net/wiki/Ninja_Gaiden_(NES)/RAM_map
  - https://tasvideos.org/GameResources/NES/NinjaGaiden
  - https://github.com/0xe1f/NinjaGaidenNES

  Not yet checked against the game running in this emulator.

  From the disassembly:
  - The names of the enemies, and what the numbers for weapons mean.
  - The score's a plain number, and the game shows it as four digits.
  - Health is 16 when full: the bar has eight marks, worth two each.
  - There are eight slots for enemies and the things they throw. When
    they're full, nothing more can appear."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]))

(def sha1
  "Ninja Gaiden (USA), without its header. See nes.rom/rom-hash."
  "15f245161179ab1959b7dc20e82add024d23aa3d")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))

(def ^:private weapons
  {0 "none" 0x80 "Art of the Fire Wheel" 0x81 "throwing star" 0x82 "windmill throwing star"
   0x84 "invincible fire wheel" 0x85 "jump and slash"})

(def enemy-names
  (dissoc
   (zipmap (range)
           ["boxer" "machine gunner" "axe thrower" "batter" "knife thrower" "crouching soldier" "jump kicker"
            "running soldier" "bat" "dog" "dog, waiting" "bird" "jetpack ninja" "running ninja" "stone man"
            "ghoul, crouched" "ghoul, waiting" "bullet" "axe" "knife" "bullet" "shuriken" "stone man's ring"
            "Barbarian" "Bomberhead" "Basaquer" "Basaquer's shot" "Kelbeross" "Kelbeross's fireball" nil
            "Bloody Malth" "Bloody Malth's lightning" nil "Masked Devil" nil "Masked Devil's fireballs"
            "Masked Devil" "Jaquio" "the Demon's head" "Jaquio's fireball" "the Demon" "the Demon's fireballs"
            "Bomberhead's sickle" "the Demon's tail"])
   0x1D 0x20 0x22))

(def ryu
  [[:health [:u8 0x0065]]
   [:lives [:u8 0x0076]]
   [:ninpo [:u8 0x0064]]
   [:weapon [:enum 0x00C9 weapons]]
   [:x-on-screen [:u8.8 0x0085]]
   [:y [:u8 0x008A]]
   [:x-speed [:s8.8 0x00AC]]
   [:y-speed [:s8 0x0089]]
   [:is [:bits 0x0084 {:facing-left 6 :in-the-air 2 :flickering 4 :cant-be-hurt 1}]]
   [:touching [:bits 0x008C {:wall-on-right 0 :wall-on-left 2 :platform 4 :ladder 5}]]
   [:hurt-timer [:u8 0x0095]]])

(def game
  [[:score [:u16 0x0060]]
   [:time [:u8 0x0063]]
   [:boss-health-bar [:u8 0x0066]]
   [:area [:u8 0x006D]]
   [:room [:u8 0x006E]]
   [:screens-in-room [:u8 0x0053]]
   [:scrolled-to [:u16 0x0051]]
   [:enemies-frozen [:bits 0x00D0 {:frozen 7}]]
   [:buttons-held [:bits 0x0028 {:right 0 :left 1 :down 2 :up 3 :start 4 :select 5 :b 6 :a 7}]]
   [:frame-counter [:u8 0x00BF]]])

(defn enemies-in-use
  "The enemy slots (0-7) in use. $0073 has a bit for each."
  [s]
  (vec (for [i (range 8)
             :when (bit-test (byte-at s 0x0073) i)
             :let [type (byte-at s (+ 0x0400 i))]]
         {:slot i
          :type (enemy-names type type)
          :x (byte-at s (+ 0x0460 i))
          :y (byte-at s (+ 0x0480 i))
          :health (byte-at s (+ 0x0490 i))
          :facing (if (bit-test (byte-at s (+ 0x0440 i)) 6) "left" "right")
          :dying (bit-test (byte-at s (+ 0x0498 i)) 4)})))

(def enemies
  [[:enemies [:fn enemies-in-use]]
   [:health [:array 0x0490 8 :u8]]
   [:types [:array 0x0400 8 [:enum enemy-names]]]])

(lens/game! sha1 "Ninja Gaiden (USA)")
(lens/register! {:rom sha1 :name "Ryu" :fields ryu
                 :doc "Health (16 is full), lives, ninpo, and the weapon it's spent on. Pick a weapon to give it to him."})
(lens/register! {:rom sha1 :name "Game" :fields game
                 :doc "Score, time, where you are, and the boss's health bar."})
(lens/register! {:rom sha1 :name "Enemies" :fields enemies
                 :doc "The eight slots for enemies and what they throw. Bosses are in here too."})
