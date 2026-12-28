(ns nes.inspect.lenses.zelda-test
  (:require [clojure.test :refer [deftest is]]
            [nes.inspect.bundled :as bundled]
            [nes.bytes :as bytes]
            [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]
            [nes.inspect.text-table :as text-table]))

(defn- snapshot-with-ram [addr-values]
  {:ram (reduce (fn [ram [a v]] (assoc ram a v)) (vec (repeat 0x800 0)) addr-values)
   :cart-ram (vec (repeat 0x2000 0))})

;; Values seen on the screen west of the start, with "ABC" in file 1
(def west-of-start
  (snapshot-with-ram
   {0x0012 5, 0x00EB 0x76, 0x0070 36, 0x0084 141, 0x0098 2
    0x066F 0x22, 0x0670 0xFF, 0x0657 1
    0x0350 0x0E, 0x0071 29, 0x0085 97, 0x0099 9
    0x0638 0x0A, 0x0639 0x0B, 0x063A 0x0C, 0x063B 0x24, 0x063C 0x24, 0x063D 0x24, 0x063E 0x24, 0x063F 0x24}))

(deftest link
  (let [v (lens/interpret (bundled/fields "zelda" "Link") west-of-start)]
    (is (= {:containers 3 :filled 3.0} (:hearts v)))
    (is (= "west" (:facing v)))
    (is (= {:column 6 :row 7 :id 0x76} (:screen v)))
    (is (= "wooden sword" (:sword v)))))

(deftest screen
  (let [[e] (:enemies (lens/interpret (bundled/fields "zelda" "Screen") west-of-start))]
    (is (= {:slot 1 :type 0x0E :x 29 :y 97 :facing "north-east"} (dissoc e :invincible-for)))))

(deftest save-file-names
  (is (= "ABC     " (:file-1-name (lens/interpret (bundled/fields "zelda" "Save files") west-of-start)))))

(def ^:private cave-letters (bundled/table "zelda" :cave-letters))

(deftest cave-text-encoding
  ;; "HI" then a new line, "YO", the end: H, I+$80, Y, O+$C0
  (is (= "HI|YO⏹" (text-table/decode cave-letters [0x11 (+ 0x80 0x12) 0x22 (+ 0xC0 0x18)])))
  (is (= [0x11 (+ 0x80 0x12) 0x22 (+ 0xC0 0x18)] (text-table/encode cave-letters "HI|YO⏹"))))

(deftest shops
  ;; the potion shop's three things, with flags in their top 2 bits, and nothing in the middle
  (let [rom (reduce (fn [r [a v]] (assoc r a v)) (vec (repeat 0x18700 0))
                    {0x1862E 0x1F, 0x1862F 0xFF, 0x18630 0x60, 0x1866A 40, 0x1866C 68})
        s (snapshot/with-rom-file west-of-start (bytes/from rom))]
    (is (= [{:item "blue potion" :price 40} {:item "red potion" :price 68}]
           (:potion-shop (lens/interpret (bundled/fields "zelda" "Shops") s))))))
