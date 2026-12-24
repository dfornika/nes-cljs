(ns nes.inspect.lenses.classics-test
  "The Super Mario Bros., Metroid and Castlevania lenses, on made-up memory."
  (:require [clojure.test :refer [deftest is testing]]
            [nes.inspect.lens :as lens]
            [nes.inspect.lenses.castlevania :as castlevania]
            [nes.inspect.lenses.metroid :as metroid]
            [nes.inspect.lenses.smb :as smb]))

(defn- snapshot-with
  "Memory with `addr-values` in it: {address byte}."
  [addr-values]
  (reduce (fn [s [a v]] (if (< a 0x800) (assoc-in s [:ram a] v) (assoc-in s [:cart-ram (- a 0x6000)] v)))
          {:ram (vec (repeat 0x800 0)) :cart-ram (vec (repeat 0x2000 0))
           :ppu {:nametables (vec (repeat 0x1000 0x24))}}
          addr-values))

(deftest every-field-reads-and-every-address-is-in-memory
  (doseq [rom [smb/sha1 metroid/sha1 castlevania/sha1 castlevania/rev-1-sha1]
          :let [lenses (remove #(= :any (:matched-by %)) (lens/lenses-for {:sha1 rom}))]]
    (is (= 3 (count lenses)))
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
           (select-keys (lens/interpret smb/mario s) [:power :x-in-level :x-speed :doing])))
    (is (= {:world 1 :level 2 :score-in-tens 10005 :time 379}
           (select-keys (lens/interpret smb/game s) [:world :level :score-in-tens :time])))
    (is (= [[0 "Goomba" 384] [5 "power-up" 0]]
           (map (juxt :slot :type :x-in-level) (:enemies (lens/interpret smb/enemies s)))))))

(deftest metroid
  (let [s (snapshot-with {0x0106 0x95, 0x0107 0x27, 0x6878 0x11, 0x6879 30, 0x0074 0x11
                          0x6B04 4, 0x0410 100, 0x0411 50, 0x041B 3})]
    (is (= {:full-tanks 2 :energy 79} (:energy (lens/interpret metroid/samus s))))
    (is (= 2795 (:energy-in-tenths (lens/interpret metroid/samus s))))
    (is (= #{:bombs :maru-mari} (set (keep (fn [[k v]] (when v k)) (:items (lens/interpret metroid/gear s))))))
    (is (= "Norfair" (:area (lens/interpret metroid/world s))))
    (is (= [{:slot 1 :type 0 :x 50 :y 100 :hit-points 3 :frozen true :tough false}]
           (:enemies (lens/interpret metroid/world s))))))

(deftest castlevania
  (let [s (snapshot-with {0x0045 0x40, 0x0071 5, 0x015B 0x0B, 0x0070 2, 0x0040 0x10, 0x0041 2
                          0x07FC 0x50, 0x07FD 0x43, 0x07FE 0x02, 0x0042 0x97, 0x0043 0x02
                          0x0437 9, 0x038F 200, 0x0357 144})]
    (is (= {:health 64 :hearts 5 :weapon "holy water" :whip "long chain" :x-in-stage 528}
           (select-keys (lens/interpret castlevania/simon s) [:health :hearts :weapon :whip :x-in-stage])))
    (is (= {:score 24350 :time 297} (select-keys (lens/interpret castlevania/game s) [:score :time])))
    (is (= [["Simon" 0] ["enemy" 200]]
           (map (juxt :is :x) (:in-use (lens/interpret castlevania/objects s)))))))
