(ns nes.inspect.lens-test
  (:require [nes.bytes :as bytes]
            [clojure.test :refer [deftest is testing]]
            [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]))

(deftest several-lenses-per-rom
  (lens/register! {:rom "test.nes" :name "B" :fields {:b [:u8 1]}})
  (lens/register! {:rom "0123abcd" :name "A" :fields {:a [:u8 0]}})
  (lens/register! {:rom "other.nes" :name "C" :fields {:c [:u8 2]}})
  (try
    (let [found (lens/lenses-for {:sha1 "0123abcd" :name "test.nes"})]
      ;; the game's own, in the order registered, then ones for any game
      (is (= ["B" "A" "Machine"] (map :name found)))
      (is (= [:file-name :sha1 :any] (map :matched-by found))))
    ;; registering the same name again replaces it, keeping its place
    (lens/register! {:rom "test.nes" :name "B" :fields {:b2 [:u8 1]}})
    (is (= {:b2 [:u8 1]} (lens/lens-for "test.nes")))
    (is (= ["B" "A" "Machine"] (map :name (lens/lenses-for {:sha1 "0123abcd" :name "test.nes"}))))
    ;; the two-argument form is a lens called "Main"
    (lens/register! "two.nes" {:x [:u8 3]})
    (is (= "Main" (:name (first (lens/lenses-for {:name "two.nes"})))))
    (finally
      (doseq [[r n] [["test.nes" "B"] ["0123abcd" "A"] ["other.nes" "C"] ["two.nes" "Main"]]]
        (lens/unregister! r n)))))

(defn- snap-with [ram rom]
  (snapshot/with-rom-file
    {:ram (reduce (fn [r [a v]] (assoc r a v)) (vec (repeat 0x800 0)) ram)
     :cart-ram (vec (repeat 0x2000 0))}
    (bytes/from rom)))

(def table {1 "A" 2 "B" 32 " "})

(deftest reading-rom-and-text
  (let [s (snap-with {0x10 1 0x11 2 0x12 32} [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 7 9 1 2])]
    (is (= 7 (lens/read-field s [:rom [:u8 16]])))
    (is (= [7 9] (lens/read-field s [:rom [:array 16 2 :u8]])))
    (is (= "AB" (lens/read-field s [:rom [:text 18 2 table]])))
    (is (= "AB " (lens/read-field s [:text 0x10 3 table])))
    (is (= {:on "on" :n 9} (lens/read-field s [:rom [:struct 16 [:on [:enum {7 "on"}] :n :u8]]])))))

(deftest writing
  (let [s (snap-with {0x20 2r1000} [])]
    (is (= [{:space :cpu :addr 0x10 :value 42}] (lens/writes s [:u8 0x10] 42)))
    (is (= [{:space :cpu :addr 0x10 :value 0xFF}] (lens/writes s [:s8 0x10] -1)))
    (is (= [{:space :cpu :addr 0x10 :value 0x34} {:space :cpu :addr 0x11 :value 0x12}]
           (lens/writes s [:u16 0x10] 0x1234)))
    (is (= [{:space :cpu :addr 0x10 :value 1}] (lens/writes s [:enum 0x10 {0 "air" 1 "ground"}] "ground")))
    (is (= [{:space :cpu :addr 0x20 :value 2r1001}] (lens/writes s [:bits 0x20 {:a 0 :d 3}] [:a] true)))
    (is (= [{:space :cpu :addr 0x20 :value 0}] (lens/writes s [:bits 0x20 {:a 0 :d 3}] [:d] false)))
    (is (= [{:space :cpu :addr 0x10 :value 0x12} {:space :cpu :addr 0x11 :value 0x34}]
           (lens/writes s [:bcd 0x10 2] 1234)))
    (let [spec [:bcd-le 0x10 3]
          written (lens/writes s spec 12345)]
      (is (= [[0x10 0x45] [0x11 0x23] [0x12 0x01]] (map (juxt :addr :value) written)) "last digits first")
      (is (= 12345 (lens/read-field (snap-with (into {} (map (juxt :addr :value) written)) []) spec))))
    (is (= [{:space :cpu :addr 0x11 :value 5}]
           (lens/writes s [:struct 0x10 [:x :u8 :y :u8]] [:y] 5)))
    (is (= [{:space :cpu :addr 0x12 :value 5}] (lens/writes s [:array 0x10 4 :u8] [2] 5)))
    (is (= [{:space :rom :addr 0x2E953 :value 28}]
           (lens/writes s [:rom [:struct 0x2E952 [:heat :u8 :air :u8]]] [:air] 28)))
    (is (= [{:space :rom :addr 5 :value 2} {:space :rom :addr 6 :value 1} {:space :rom :addr 7 :value 32}]
           (lens/writes s [:rom [:text 5 3 table]] "BA")))
    (is (nil? (lens/writes s [:fn identity] 1)))))

(deftest what-can-be-edited
  (is (lens/editable? [:u8 1]))
  (is (lens/editable? [:rom [:u8 1]]))
  (is (lens/editable? [:struct 0 [:x :u8]] [:x]))
  (is (not (lens/editable? [:struct 0 [:x :u8]])))
  (is (lens/editable? [:rom [:array 0 3 :u8]] [1]))
  (is (lens/editable? [:bits 0 {:a 0}] [:a]))
  (is (not (lens/editable? [:fn identity])))
  (is (not (lens/editable? [:screen-text table]))))

(deftest parts-of-bytes-and-numbers-in-pieces
  (let [s (snap-with {0x10 0x34 0x11 0x12 0x20 2r10100110 0x30 5 0x31 4 0x32 3 0x400 1} [])
        read #(lens/read-field s %)]
    (is (= 0x134 (read [:split 0x10 0x400])))
    (is (= 0x011234 (read [:split 0x10 0x11 0x400])))
    (is (= [10 6 1] (map read [[:part 0x20 4 4] [:part 0x20 0 4] [:part 0x20 5 1]])))
    (is (= [true false] (map read [[:bit 0x20 7] [:bit 0x20 0]])))
    (is (= 345 (read [:digits-le 0x30 3])))
    (is (= 6 (read [:adjust {:plus 1} [:u8 0x30]])))
    (is (= 2.5 (read [:adjust {:divide 2} [:u8 0x30]])))
    (is (= 53 (read [:sum [[:adjust {:times 10} [:u8 0x30]] [:u8 0x32]]])))
    (is (= {:high 10 :five 5} (read [:group [[:high [:part 0x20 4 4]] [:five [:u8 0x30]]]])))
    (is (= "right" (read [:enum [:part 0x20 5 1] {0 "left" 1 "right"}])))
    (is (= ["other" 5] (map read [[:enum 0x30 {1 "one"} "other"] [:enum 0x30 {1 "one"}]])))
    (is (= ["b, c" "fine"] (map read [[:flags 0x20 {1 "b" 0 "a" 2 "c"} "fine"] [:flags 0x7FF {0 "a"} "fine"]])))
    (testing "where nothing can be read"
      (is (every? nil? (map read [[:split 0x10 0x4000] [:part 0x4000 0 4] [:bit 0x4000 0] [:adjust {:plus 1} [:u8 0x4000]]
                                  [:sum [[:u8 0x4000]]] [:slot]]))))))

(deftest tables-of-things
  (let [s (snap-with {0x10 1, 0x11 0, 0x12 2       ; in use: slots 0 and 2
                      0x20 9, 0x21 8, 0x22 7
                      0x30 1, 0x34 2, 0x38 3       ; four bytes to a slot
                      0x40 2r100, 0x41 2r10} [])
        table (fn [m] (lens/read-field s [:table m]))]
    (is (= [{:slot 0 :x 9 :hp 1} {:slot 2 :x 7 :hp 3}]
           (table {:slots 3 :in-use [:u8 0x10] :columns [[:slot [:slot]] [:x [:u8 0x20]] [:hp [:every 4 [:u8 0x30]]]]})))
    (is (= [1 2 3] (map :hp (table {:slots 3 :every 4 :columns [[:hp [:u8 0x30]]]}))))
    (is (= [8 7] (map :x (table {:slots [1 2] :columns [[:x [:u8 0x20]]]}))) "addresses are slot 0's")
    (is (= [2] (map :slot (table {:slots 3 :in-use [:u8 0x10] :empty #{0 1} :columns [[:slot [:slot]]]}))))
    (is (= [0 1 2] (map :slot (table {:slots 3 :in-use [:u8 0x10] :always #{1} :columns [[:slot [:slot]]]}))))
    (is (= [2 9] (map :slot (table {:slots 16 :in-use [:slot-bit 0x40] :columns [[:slot [:slot]]]}))) "a bit for each")
    (is (= [2 9] (map :slot (table {:slots 16 :every 4 :in-use [:slot-bit 0x40] :columns [[:slot [:slot]]]}))))
    (is (= 2 (lens/read-field s [:count [:table {:slots 3 :in-use [:u8 0x10] :columns [[:slot [:slot]]]}]])))
    (let [many (for [i (range 20)] [(keyword (str "c" i)) [:slot]])]
      (is (= (map first many) (keys (first (table {:slots 1 :columns many})))) "columns stay in order"))))

(deftest writing-parts-and-pieces
  (let [s (snap-with {0x20 2r10100110} [])
        writes (fn [& args] (mapv (juxt :addr :value) (apply lens/writes s args)))]
    (is (= [[0x10 0x34] [0x400 1]] (writes [:split 0x10 0x400] 0x134)))
    (is (= [[0x20 2r00110110]] (writes [:part 0x20 4 4] 3)))
    (is (= [[0x20 2r10100111]] (writes [:bit 0x20 0] true)))
    (is (= [[0x20 2r10000110]] (writes [:enum [:part 0x20 5 1] {0 "left" 1 "right"}] "left")))
    (is (= [[0x30 5] [0x31 4] [0x32 3]] (writes [:digits-le 0x30 3] 345)))
    (is (= [[0x10 7]] (writes [:adjust {:plus 1} [:u8 0x10]] 8)))
    (is (= [[0x10 0xD2] [0x11 4]] (writes [:adjust {:times 10} [:split 0x10 0x11]] 12340)))
    (is (= [[0x10 0x80] [0x11 1]] (writes [:adjust {:divide 256} [:split 0x10 0x11]] 1.5)))
    (is (= [[0x11 9]] (writes [:group [[:a [:u8 0x10]] [:b [:u8 0x11]]]] [:b] 9)))
    (is (= [] (writes [:enum 0x10 {0 "no"}] "what?")))
    (is (lens/editable? [:adjust {:plus 1} [:u8 1]]))
    (is (lens/editable? [:group [[:a [:u8 1]] [:b [:sum [[:u8 1]]]]]] [:a]))
    (is (not (lens/editable? [:group [[:a [:u8 1]] [:b [:sum [[:u8 1]]]]]] [:b])))
    (is (not-any? lens/editable? [[:sum [[:u8 1]]] [:slot] [:table {:slots 1 :columns []}] [:flags 1 {} ""]
                                  [:enum [:slot] {}]]))))
