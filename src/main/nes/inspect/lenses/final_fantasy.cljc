(ns nes.inspect.lenses.final-fantasy
  "Lenses for Final Fantasy (USA), Square, 1990.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), and Disch's commented disassembly, which
  has much more:
  - https://datacrystal.tcrf.net/wiki/Final_Fantasy/RAM_map
  - https://github.com/Entroper/FF1Disassembly

  Not yet checked against the game running in this emulator.

  Things to know:
  - The party is kept in the cartridge's memory, not the console's: 64
    bytes for each character from $6100, and their magic from $6300. Saving
    copies it all to $6400, which a battery keeps.
  - Where the two disagree, this follows the disassembly: magic left to
    use comes before the most there can be, and a character's level is
    kept as one less than it is.
  - A weapon or piece of armor is a number, plus 128 if it's being worn.
  - Spells are numbered 1 to 8 within their level, 0 for none."
  (:require [clojure.string :as str]
            [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]
            [nes.inspect.text-table :as text-table]))

(def sha1
  "Final Fantasy (USA), without its header. See nes.rom/rom-hash."
  "c9cfbf5455085e198dce039298b083cd6fc88bce")

(defn- byte-at [s addr] (snapshot/cpu-byte s addr))
(defn- u16-at [s addr] (+ (byte-at s addr) (* 256 (byte-at s (inc addr)))))

(def letters
  "The game's font."
  (merge (zipmap (iterate inc 0x80)
                 (map str "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"))
         {0xBE "'" 0xBF "," 0xC0 "." 0xC2 "-" 0xC4 "!" 0xC5 "?" 0xFF " "}))

(def ^:private classes
  (zipmap (range) ["Fighter" "Thief" "Black Belt" "Red Mage" "White Mage" "Black Mage"
                   "Knight" "Ninja" "Master" "Red Wizard" "White Wizard" "Black Wizard"]))

(def ^:private ailments
  {:dead 0 :stone 1 :poison 2 :dark 3 :stunned 4 :asleep 5 :mute 6 :confused 7})

(defn- ailing
  "The ailments in byte `b`, in words."
  [b]
  (let [names (for [[k bit] (sort-by val ailments) :when (bit-test b bit)] (name k))]
    (if (seq names) (str/join ", " names) "fine")))

(defn party-members
  "The four characters, in brief."
  [s]
  (vec (for [i (range 4) :let [at (+ 0x6100 (* 64 i))]]
         {:name (str/trim (text-table/decode letters (snapshot/cpu-bytes s (+ at 2) 4)))
          :class (let [c (byte-at s at)] (classes c c))
          :level (inc (byte-at s (+ at 0x26)))
          :hp (u16-at s (+ at 0x0A))
          :most-hp (u16-at s (+ at 0x0C))
          :is (ailing (byte-at s (+ at 1)))})))

(def party
  [[:party [:fn party-members]]
   [:gold [:u24 0x601C]]
   [:orbs-lit [:struct 0x6032 [:fire :bool :water :bool :air :bool :earth :bool]]]
   [:on-foot-or [:enum 0x0042 {1 "walking" 2 "canoe" 4 "ship" 8 "airship"}]]
   [:in-a-town-or-dungeon [:bits 0x002D {:yes 0}]]
   ;; the square at the top left of the screen
   [:world-map-x [:u8 0x0027]]
   [:world-map-y [:u8 0x0028]]
   [:local-map-x [:u8 0x0029]]
   [:local-map-y [:u8 0x002A]]
   [:map-number [:u8 0x0048]]
   [:message-speed [:u8 0x00FA]]])

(defn character
  "Character `i` (0-3): their 64 bytes, and 64 more for magic."
  [i]
  (let [at (+ 0x6100 (* 64 i))
        magic (+ 0x6300 (* 64 i))]
    [[:name [:text (+ at 0x02) 4 letters]]
     [:class [:enum at classes]]
     [:is [:bits (+ at 0x01) ailments]]
     [:level-less-one [:u8 (+ at 0x26)]]
     [:experience [:u24 (+ at 0x07)]]
     [:hp [:u16 (+ at 0x0A)]]
     [:most-hp [:u16 (+ at 0x0C)]]
     [:strength [:u8 (+ at 0x10)]]
     [:agility [:u8 (+ at 0x11)]]
     [:intelligence [:u8 (+ at 0x12)]]
     [:vitality [:u8 (+ at 0x13)]]
     [:luck [:u8 (+ at 0x14)]]
     [:damage [:u8 (+ at 0x20)]]
     [:hit-percent [:u8 (+ at 0x21)]]
     [:absorb [:u8 (+ at 0x22)]]
     [:evade-percent [:u8 (+ at 0x23)]]
     [:weapons [:array (+ at 0x18) 4 :u8]]
     [:armor [:array (+ at 0x1C) 4 :u8]]
     [:magic-left [:array (+ magic 0x20) 8 :u8]]
     [:most-magic [:array (+ magic 0x28) 8 :u8]]
     [:spells-by-level [:fn (fn [s] (mapv (fn [level]
                                            (str (inc level) ": "
                                                 (str/join " " (snapshot/cpu-bytes s (+ magic (* 4 level)) 3))))
                                          (range 8)))]]]))

(def bag
  [[:key-items [:struct 0x6021 [:lute :bool :crown :bool :crystal :bool :herb :bool :mystic-key :bool :tnt :bool
                                :adamant :bool :slab :bool :ruby :bool :rod :bool :floater :bool :chime :bool
                                :tail :bool :cube :bool :bottle :bool :oxyale :bool]]]
   [:canoe [:bool 0x6012]]
   [:tents [:u8 0x6036]]
   [:cabins [:u8 0x6037]]
   [:houses [:u8 0x6038]]
   [:heal-potions [:u8 0x6039]]
   [:pure-potions [:u8 0x603A]]
   [:soft-potions [:u8 0x603B]]
   [:ship [:struct 0x6000 [:have-it :bool :x :u8 :y :u8]]]
   [:airship [:struct 0x6004 [:have-it :bool :x :u8 :y :u8]]]
   [:bridge-built [:bool 0x6008]]])

(defn enemies-in-battle
  "The enemies (up to nine) in the battle going on, or the last one. An
  enemy's number is $FF when there's nothing in its place."
  [s]
  (vec (for [i (range 9)
             :let [type (byte-at s (+ 0x6BB7 i))
                   at (+ 0x6BD3 (* 20 i))]
             :when (not= 0xFF type)]
         {:place i
          :type type
          :hp (u16-at s (+ at 2))
          :strength (byte-at s (+ at 0x0B))
          :defense (byte-at s (+ at 4))
          :experience (u16-at s (+ at 0x0D))
          :gold (u16-at s (+ at 0x0F))
          :is (ailing (byte-at s (+ at 6)))})))

(def battle
  [[:enemies [:fn enemies-in-battle]]
   [:battle-number [:u8 0x006A]]
   [:struck-first [:bool 0x6BAE]]
   [:hits-landed [:u8 0x686A]]
   [:damage [:u16 0x6882]]
   [:result [:enum 0x6B86 {0 "still going" 1 "party beaten" 2 "won" 3 "ran away"}]]
   [:steps-counter [:u8 0x00F5]]])

(text-table/register! {:rom sha1 :name "Letters" :table letters})
(lens/game! sha1 "Final Fantasy (USA)")
(lens/register! {:rom sha1 :name "Party" :fields party
                 :doc "The four Light Warriors, their gold, the orbs they've lit, and where they are."})
(doseq [i (range 4)]
  (lens/register! {:rom sha1 :name (str "Character " (inc i)) :fields (character i)
                   :doc "One character: the numbers on the status screen, what they're carrying (128 more if they're wearing it), and their magic. Numbers in magic go from level 1 to 8."}))
(lens/register! {:rom sha1 :name "Bag" :fields bag
                 :doc "What the party's carrying, and the ship, airship and bridge. Tick a box to have something."})
(lens/register! {:rom sha1 :name "Battle" :fields battle
                 :doc "The enemies in a battle, and the last blow. Out of battle, these are left over from the last one."})
