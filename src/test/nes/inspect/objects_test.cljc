(ns nes.inspect.objects-test
  (:require [clojure.test :refer [deftest is testing]]
            [nes.inspect.lenses.smb :as smb]
            [nes.inspect.objects :as objects]))

(defn- ram-with [addr-values]
  {:ram (reduce (fn [ram [a v]] (assoc ram a v)) (vec (repeat 0x800 0)) addr-values)})

(def ^:private level
  "The screen's left edge is at 1 * 256 + 240. A Goomba in slot 0, 32 pixels
  in, on the next page; a Koopa in slot 2, half off the left edge; a Goomba in
  slot 3, well ahead; what's left of one in slot 4."
  (ram-with {0x0772 3, 0x071A 1, 0x071C 240
             0x000F 1, 0x0016 6, 0x006E 2, 0x0087 16, 0x00CF 184
             0x0011 1, 0x0018 0, 0x0070 1, 0x0089 232, 0x00D1 100
             0x0012 1, 0x0019 6, 0x0071 4, 0x008A 0, 0x00D2 184
             0x001A 6, 0x0072 2, 0x008B 40, 0x00D3 184}))

(deftest found-by-way-of-a-lens
  (is (= smb/objects (objects/objects-for {:sha1 smb/sha1})))
  (is (nil? (objects/objects-for {:sha1 "no such game"}))))

(deftest where-they-are
  (is (= [{:slot 0 :name "Goomba" :x 32 :y 184 :w 16 :h 24}
          {:slot 2 :name "green Koopa" :x -8 :y 100 :w 16 :h 24}]
         (objects/on-screen smb/objects level)))
  (is (= "object 99" (:name (objects/in-slot smb/objects (assoc-in level [:ram 0x0016] 99) 0)))))

(deftest pointing-at-one
  (let [slot-at (fn [x y reach] (:slot (objects/nearest (objects/on-screen smb/objects level) x y reach)))]
    (is (= 0 (slot-at 40 190 0)))
    (is (= 0 (slot-at 55 190 10)) "a near miss")
    (is (nil? (slot-at 60 190 10)) "and one that isn't so near")
    (is (= 2 (slot-at 2 110 0)))
    (testing "where two overlap, the one whose middle is nearer"
      (let [two [{:slot 0 :x 0 :y 0 :w 16 :h 16} {:slot 1 :x 8 :y 0 :w 16 :h 16}]]
        (is (= 0 (:slot (objects/nearest two 9 8 0))))
        (is (= 1 (:slot (objects/nearest two 14 8 0))))))))

(deftest everything-about-one
  (let [all (mapcat #(objects/addresses smb/objects %) (range 6))]
    (is (= [0x0011 0x0018] (take 2 (objects/addresses smb/objects 2))))
    (is (every? #(< 0 % 0x800) all))
    (is (apply distinct? (:bytes smb/objects)))
    (doseq [k [:in-use]] (is (some #{(k smb/objects)} (:bytes smb/objects))))
    (is (not-any? #{0x0086 0x006D 0x00CE 0x0057} all) "and nothing of Mario's")))

(deftest following-one
  (let [spec smb/objects
        with (fn [s & avs] (update s :ram #(apply assoc % avs)))
        chosen {0 {:name "Goomba" :values (objects/values spec level 0)}}
        step (fn [chosen s] (objects/follow spec s chosen))
        x-of (fn [chosen] (some (fn [[a v]] (when (= a 0x0087) v)) (get-in chosen [0 :values])))]
    (testing "as it walks"
      (is (= 15 (x-of (step chosen (with level 0x0087 15))))))
    (testing "squashed, it's gone, and stays gone"
      (let [gone (step chosen (with level 0x000F 0))]
        (is (get-in gone [0 :gone?]))
        (is (some #{[0x000F 0]} (get-in gone [0 :values])))
        (is (get-in (step gone (with level 0x000F 0)) [0 :gone?]))
        (is (= {} (step gone level)) "until something else has its slot")))
    (testing "when the level is loaded again, it's only away"
      (let [loading (with level 0x0772 0, 0x000F 0, 0x0087 0)
            away (-> chosen (step loading) (step (with loading 0x0772 3)))]
        (is (get-in away [0 :away?]))
        (is (not (get-in away [0 :gone?])))
        (is (= 16 (x-of away)) "with the last we saw of it")
        (is (= {} (step away level)) "until something else has its slot")
        (is (get-in (objects/put-back spec loading away) [0 :away?]))
        (let [back (objects/put-back spec level away)]
          (is (= chosen back) "or it's put back in the level")
          (is (= 16 (x-of (step back level)))))))))
