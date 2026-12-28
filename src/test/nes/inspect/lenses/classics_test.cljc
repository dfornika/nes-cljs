(ns nes.inspect.lenses.classics-test
  "The lenses for commercial games, on made-up memory. (Mega Man 2 and Zelda,
  which came first, have tests of their own.)"
  (:require [clojure.test :refer [deftest is testing]]
            [nes.inspect.bundled :as bundled]
            [nes.inspect.lens :as lens]
            [nes.inspect.lens-schema :as lens-schema]
            [nes.inspect.lenses :as lenses]
            [nes.inspect.text-table :as text-table]))

(defn- snapshot-with
  "Memory with `addr-values` in it: {address byte}."
  [addr-values]
  (reduce (fn [s [a v]] (if (< a 0x800) (assoc-in s [:ram a] v) (assoc-in s [:cart-ram (- a 0x6000)] v)))
          {:ram (vec (repeat 0x800 0)) :cart-ram (vec (repeat 0x2000 0))
           :ppu {:nametables (vec (repeat 0x1000 0x24))}}
          addr-values))

(deftest every-file-is-as-the-schema-says
  (doseq [[game file] lenses/files]
    (testing game
      (is (nil? (lens-schema/problems file))))))

(deftest every-field-reads-and-every-address-is-in-memory
  (doseq [[game n] {"smb" 3, "metroid" 3, "castlevania" 3, "smb3" 5, "smb2" 3, "batman" 3, "final-fantasy" 7
                    "megaman3" 4, "ninja-gaiden" 3, "ninja-gaiden-2" 3, "punch-out" 3}
          rom (bundled/sha1s game)
          :let [lenses (remove #(= :any (:matched-by %)) (lens/lenses-for {:sha1 rom}))]]
    (is (= n (count lenses)))
    (doseq [{:keys [name fields]} lenses]
      (testing name
        (is (apply distinct? (map first fields)))
        (is (every? some? (vals (lens/interpret fields (snapshot-with {})))))))))

(deftest super-mario-bros
  (let [s (snapshot-with {0x0756 2, 0x006D 1, 0x0086 0x20, 0x0057 0xF0, 0x000E 8
                          0x075F 0, 0x075C 1, 0x0760 2, 0x07DE 1, 0x07E2 5, 0x07F8 3, 0x07F9 7, 0x07FA 9
                          ;; a Goomba in slot 0, nothing in slot 1 (but what was there), a power-up in 5
                          0x000F 1, 0x0016 6, 0x006E 1, 0x0087 0x80, 0x00CF 184
                          0x0017 6, 0x0014 1, 0x001B 0x2E})]
    (is (= {:power "fiery" :x-in-level 288 :x-speed -16 :doing "playing"}
           (select-keys (lens/interpret (bundled/fields "smb" "Mario") s) [:power :x-in-level :x-speed :doing])))
    (is (= {:world 1 :level 2 :score-in-tens 10005 :time 379}
           (select-keys (lens/interpret (bundled/fields "smb" "Game") s) [:world :level :score-in-tens :time])))
    (is (= [[0 "Goomba" 384] [5 "power-up" 0]]
           (map (juxt :slot :type :x-in-level) (:enemies (lens/interpret (bundled/fields "smb" "Enemies") s)))))))

(deftest super-mario-bros-3
  (let [s (snapshot-with {0x00ED 3, 0x0075 2, 0x0090 0x10, 0x00EF 0x40, 0x0727 0
                          0x0715 0, 0x0716 4, 0x0717 0xD2, 0x05EE 2, 0x05EF 9, 0x05F0 1, 0x070A 1
                          0x0736 4, 0x7D80 12, 0x7D81 8, 0x7D9C 3, 0x7DA2 77, 0x7DA3 1, 0x7DC5 9
                          ;; a Goomba in slot 4; slot 2 had a Koopa, but it's gone
                          0x0665 2, 0x0675 0x72, 0x007A 1, 0x0095 0x20, 0x0673 0x6C})]
    (is (= {:wearing "raccoon" :x-in-level 528 :facing "right"}
           (select-keys (lens/interpret (bundled/fields "smb3" "Mario") s) [:wearing :x-in-level :facing])))
    (is (= {:world 1 :score 12340 :time 291 :kind-of-level "plains"}
           (select-keys (lens/interpret (bundled/fields "smb3" "Game") s) [:world :score :time :kind-of-level])))
    (let [{:keys [lives coins cards items]} (lens/interpret (bundled/fields "smb3" "Mario's things") s)]
      (is (= [4 77 ["star" "none" "none"] ["whistle" "P-wing" "nothing"]] [lives coins cards (take 3 items)])))
    (is (= [9 "mushroom"] ((juxt :coins (comp first :items)) (lens/interpret (bundled/fields "smb3" "Luigi's things") s))))
    (is (= [{:slot 4 :type "Goomba" :doing "going about its business" :x-in-level 288 :y-in-level 0}]
           (:objects (lens/interpret (bundled/fields "smb3" "Objects") s))))
    (testing "giving Mario a frog suit"
      (is (= [{:space :cpu :addr 0x0578 :value 5}]
             (lens/writes s (second (first (filter #(= :change-into (first %)) (bundled/fields "smb3" "Mario")))) "frog"))))
    (testing "words can be read and written"
      (let [words "Quick, xylophone!"]
        (is (= words (text-table/decode (bundled/letters "smb3" "Words") (text-table/encode (bundled/letters "smb3" "Words") words))))))))

(deftest metroid
  (let [s (snapshot-with {0x0106 0x95, 0x0107 0x27, 0x6878 0x11, 0x6879 30, 0x0074 0x11
                          0x6B04 4, 0x0410 100, 0x0411 50, 0x041B 3})]
    (is (= {:full-tanks 2 :energy 79} (:energy (lens/interpret (bundled/fields "metroid" "Samus") s))))
    (is (= 2795 (:energy-in-tenths (lens/interpret (bundled/fields "metroid" "Samus") s))))
    (is (= #{:bombs :maru-mari} (set (keep (fn [[k v]] (when v k)) (:items (lens/interpret (bundled/fields "metroid" "Gear") s))))))
    (is (= "Norfair" (:area (lens/interpret (bundled/fields "metroid" "World") s))))
    (is (= [{:slot 1 :type 0 :x 50 :y 100 :hit-points 3 :frozen "yes" :tough false}]
           (:enemies (lens/interpret (bundled/fields "metroid" "World") s))))))

(deftest castlevania
  (let [s (snapshot-with {0x0045 0x40, 0x0071 5, 0x015B 0x0B, 0x0070 2, 0x0040 0x10, 0x0041 2
                          0x07FC 0x50, 0x07FD 0x43, 0x07FE 0x02, 0x0042 0x97, 0x0043 0x02
                          0x0437 9, 0x038F 200, 0x0357 144})]
    (is (= {:health 64 :hearts 5 :weapon "holy water" :whip "long chain" :x-in-stage 528}
           (select-keys (lens/interpret (bundled/fields "castlevania" "Simon") s) [:health :hearts :weapon :whip :x-in-stage])))
    (is (= {:score 24350 :time 297} (select-keys (lens/interpret (bundled/fields "castlevania" "Game") s) [:score :time])))
    (is (= [["Simon" 0] ["enemy" 200]]
           (map (juxt :is :x) (:in-use (lens/interpret (bundled/fields "castlevania" "Objects") s)))))))

(defn- read-lens [fields s ks] (select-keys (lens/interpret fields s) ks))
(defn- spec-of [fields k] (some (fn [[name spec]] (when (= k name) spec)) fields))

(deftest super-mario-bros-2
  (let [s (snapshot-with {0x008F 1, 0x04C2 0x1F, 0x04ED 3, 0x0014 2, 0x0028 0x30, 0x0531 19, 0x062F 4
                          ;; a key in slot 2
                          0x0053 1, 0x0092 0x3D, 0x0017 1, 0x002B 8, 0x0021 0, 0x0035 144})]
    (is (= {:playing-as "the princess" :health "2 hearts" :x-in-level 560}
           (read-lens (bundled/fields "smb2" "Player") s [:playing-as :health :x-in-level])))
    (is (= {:level "7-2" :levels-finished-as {:mario 0 :princess 0 :toad 4 :luigi 0}}
           (read-lens (bundled/fields "smb2" "Game") s [:level :levels-finished-as])))
    (is (= [{:slot 2 :type "key" :state "about" :x-in-level 264 :y-in-level 144 :hits-left 0}]
           (:things (lens/interpret (bundled/fields "smb2" "Things") s))))
    (is (= [{:space :cpu :addr 0x04C2 :value 0x3F}]
           (lens/writes s (spec-of (bundled/fields "smb2" "Player") :health) "4 hearts")))))

(deftest punch-out
  (let [s (snapshot-with {0x0001 4, 0x0391 96, 0x0323 1, 0x0324 5, 0x0342 3, 0x0398 40
                          0x0302 2, 0x0304 3, 0x0305 7, 0x03EA 1, 0x03EC 5, 0x00C2 0x9C})]
    (is (= {:health 96 :hearts 15 :stars 3} (read-lens (bundled/fields "punch-out" "Little Mac") s [:health :hearts :stars])))
    (is (= {:opponent "King Hippo" :health 40} (read-lens (bundled/fields "punch-out" "Opponent") s [:opponent :health])))
    (is (= {:minute 2 :seconds 37 :points 1050 :the-count 3}
           (read-lens (bundled/fields "punch-out" "Fight") s [:minute :seconds :points :the-count])))))

(deftest ninja-gaiden
  (let [s (snapshot-with {0x0065 16, 0x0064 20, 0x00C9 0x85, 0x0060 0x34, 0x0061 2, 0x0063 150
                          ;; a bird in slot 3; slot 0 had a boxer, but it's gone
                          0x0073 8, 0x0403 11, 0x0463 200, 0x0483 90, 0x0493 1, 0x0443 0x40})]
    (is (= {:health 16 :ninpo 20 :weapon "jump and slash"} (read-lens (bundled/fields "ninja-gaiden" "Ryu") s [:health :ninpo :weapon])))
    (is (= {:score 564 :time 150} (read-lens (bundled/fields "ninja-gaiden" "Game") s [:score :time])))
    (is (= [{:slot 3 :type "bird" :x 200 :y 90 :health 1 :facing "left" :dying false}]
           (:enemies (lens/interpret (bundled/fields "ninja-gaiden" "Enemies") s))))
    (testing "the names at the end of the list are in the right places"
      (is (= ["Bloody Malth" "Jaquio" "the Demon's tail"] (map (bundled/table "ninja-gaiden" :enemies) [0x1E 0x25 0x2B]))))))

(deftest ninja-gaiden-2
  (let [s (snapshot-with {0x0080 16, 0x007D 1, 0x0048 7, 0x009B 0x3A, 0x00A1 4, 0x00A2 3, 0x00A3 2, 0x00AB 9, 0x00AD 1
                          ;; a sprinter in slot 15, and a boss in 23
                          0x0049 0x80, 0x04E7 0x12, 0x055F 77, 0x004A 0x80, 0x04EF 0x88, 0x0537 0x20, 0x060F 12})]
    (is (= {:health 16 :weapon "windmill star" :shadows {:first true :second true}}
           (read-lens (bundled/fields "ninja-gaiden-2" "Ryu") s [:health :weapon :shadows])))
    (is (= {:stage {:act 7 :part 2} :score 234 :time 109} (read-lens (bundled/fields "ninja-gaiden-2" "Game") s [:stage :score :time])))
    (is (= [[15 "sprinter" 77 0 false] [23 "Baron Spider" 0 12 true]]
           (map (juxt :slot :type :x :health :boss) (:enemies (lens/interpret (bundled/fields "ninja-gaiden-2" "Enemies") s)))))))

(deftest mega-man-3
  (let [s (snapshot-with {0x00A2 0x9C, 0x00AE 0x12, 0x00A0 11, 0x00A4 0x8A, 0x0022 3, 0x0380 1, 0x0360 4
                          0x0400 0x80, 0x0420 1, 0x0310 0xC0, 0x0390 2, 0x04F0 0xF5})]
    (is (= {:energy 28 :lives 12 :weapon "Rush Jet" :x-in-stage 260 :x-speed 1.5}
           (read-lens (bundled/fields "megaman3" "Mega Man") s [:energy :lives :weapon :x-in-stage :x-speed])))
    (is (= [{:weapon "Needle Cannon" :has-it true :energy 10}]
           (filter :has-it (:weapons (lens/interpret (bundled/fields "megaman3" "Weapons") s)))))
    (is (= 0x00AD (second (spec-of (bundled/fields "megaman3" "Weapons") :rush-jet))))
    (is (= "Hard Man" (:stage (lens/interpret (bundled/fields "megaman3" "Stage") s))))
    (is (= [{:slot 16 :type 0 :boss true :x-in-stage 512 :y 0 :energy 21}]
           (:objects (lens/interpret (bundled/fields "megaman3" "Objects") s))))))

(deftest batman
  (let [s (snapshot-with {0x00B7 8, 0x00A6 0x50, 0x0088 12, 0x00D3 2, 0x00D4 1, 0x05E0 0xFF})]
    (is (= {:health 8 :weapon "Batarang" :x-in-level 513} (read-lens (bundled/fields "batman" "Batman") s [:health :weapon :x-in-level])))
    ;; the levels with a boss that the speedrun script waits for
    (is (= ["1-3" "2-4" "3-4" "4-4" "5-2" "5-3"]
           (map #(:level (lens/interpret (bundled/fields "batman" "Game") (snapshot-with {0x0088 %}))) [4 12 20 28 32 34])))
    (is (= -1 (:boss-health (lens/interpret (bundled/fields "batman" "Game") s))))))

(deftest final-fantasy
  (let [name (text-table/encode (bundled/letters "final-fantasy" "Letters") "Mog ")
        s (snapshot-with (merge {0x6140 5, 0x6141 0x05, 0x6166 9, 0x614A 0x2C, 0x614B 1, 0x614C 0x90, 0x614D 1
                                 0x601C 0x40, 0x601D 0x42, 0x601E 0x0F, 0x6033 1, 0x6021 1, 0x6030 1
                                 0x6360 3, 0x6368 4, 0x6340 1
                                 ;; one enemy in the third place
                                 0x6BB9 0x20, 0x6BFD 0x0A}
                                (zipmap (iterate inc 0x6142) name)
                                (zipmap [0x6BB7 0x6BB8 0x6BBA 0x6BBB 0x6BBC 0x6BBD 0x6BBE 0x6BBF] (repeat 0xFF))))]
    (is (= {:name "Mog " :class "Black Mage" :level 10 :hp 300 :most-hp 400 :is "dead, poison"}
           (nth (:party (lens/interpret (bundled/fields "final-fantasy" "Party") s)) 1)))
    (is (= {:gold 1000000 :orbs-lit {:fire false :water true :air false :earth false}}
           (read-lens (bundled/fields "final-fantasy" "Party") s [:gold :orbs-lit])))
    (is (= #{:lute :oxyale} (set (keep (fn [[k v]] (when v k)) (:key-items (lens/interpret (bundled/fields "final-fantasy" "Bag") s))))))
    (let [mage (lens/interpret (bundled/fields "final-fantasy" "Character 2") s)]
      (is (= [3 4 {:level 1 :spells [1 0 0]}] [(first (:magic-left mage)) (first (:most-magic mage)) (first (:spells-by-level mage))])))
    (is (= [[2 0x20 10]] (map (juxt :place :type :hp) (:enemies (lens/interpret (bundled/fields "final-fantasy" "Battle") s)))))
    (testing "a million gold is three bytes"
      (is (= [0x40 0x42 0x0F] (map :value (lens/writes s (spec-of (bundled/fields "final-fantasy" "Party") :gold) 1000000)))))))

(deftest another-version
  (let [rom {:sha1 "not one we know" :name "smb-europe.nes"}
        own (fn [rom] (remove #(= :any (:matched-by %)) (lens/lenses-for rom)))]
    (is (empty? (own rom)))
    (is (= [["Mario" :borrowed] ["Game" :borrowed] ["Enemies" :borrowed]]
           (map (juxt :name :matched-by) (own (assoc rom :treat-as (bundled/sha1 "smb"))))))
    (is (= ["Letters"] (map :name (text-table/tables-for (assoc rom :treat-as (bundled/sha1 "smb"))))))
    (is (some #(= "Super Mario Bros. (World)" (:title %)) (lens/known-games)))))

(deftest a-place-can-be-set
  (testing "positions kept in two bytes, and numbers shown from one, are written back as the game has them"
    (is (= [[0x0086 0x20] [0x006D 1]]
           (map (juxt :addr :value)
                (lens/writes (snapshot-with {}) (spec-of (bundled/fields "smb" "Mario") :x-in-level) 288))))
    (is (= [[0x075F 7]]
           (map (juxt :addr :value) (lens/writes (snapshot-with {}) (spec-of (bundled/fields "smb" "Game") :world) 8))))))
