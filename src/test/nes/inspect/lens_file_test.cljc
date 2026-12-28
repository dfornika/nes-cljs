(ns nes.inspect.lens-file-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [nes.inspect.lens :as lens]
            [nes.inspect.lens-file :as lens-file]
            [nes.inspect.lens-schema :as lens-schema]
            [nes.inspect.lenses :as lenses]
            [nes.inspect.text-table :as text-table]))

(def ^:private one (apply str (repeat 40 "1")))
(def ^:private two (apply str (repeat 40 "2")))

(def ^:private file
  {:roms {one "A game" two "A game (Rev 1)"}
   :tables {:enemies {6 "Goomba"}
            :letters [:runs {0x0A "ABC" 0x24 " "}]
            :boxes {6 [0 8 16 16]}}
   :text-tables [{:name "Letters" :table :letters}]
   :lenses [{:name "Enemies"
             :fields [[:first-one [:enum 0x0016 :enemies]]
                      [:all [:array 0x0016 6 [:enum :enemies]]]
                      [:pair [:struct 0x0016 [:a [:enum :enemies] :b :u8]]]
                      [:words [:text 0x0300 3 :letters]]
                      [:table [:table {:slots 6
                                       :in-use [:u8 0x000F]
                                       :empty #{[:range 0 2] 9}
                                       :columns [[:type [:enum 0x0016 :enemies]]]}]]]
             :objects {:slots 6 :in-use 0x000F :type [0x0016 :enemies] :x {:low 0x0087} :y {:low 0x00CF}
                       :box [0 0 16 16] :boxes [[0x0016 :boxes]] :bytes [0x000F 0x0016]
                       :stops [[0x0747 #{[:range 1 3]} 0]]}}
            {:name "Rev 1 only" :only [two] :fields [[:title [:rom [:text 0x8000 3 :letters]]]]}]})

(deftest filling-in
  (let [{:keys [lenses text-tables]} (lens-file/entries file)
        {:keys [fields objects]} (first lenses)
        field (into {} fields)]
    (is (nil? (lens-schema/problems file)))
    (is (= [[one "Enemies"] [two "Enemies"] [two "Rev 1 only"]] (map (juxt :rom :name) lenses)))
    (is (= [one two] (map :rom text-tables)))
    (is (= {0x0A "A" 0x0B "B" 0x0C "C" 0x24 " "} (:table (first text-tables)) (last (:words field))))
    (is (= [:enum 0x0016 {6 "Goomba"}] (:first-one field)))
    (is (= [:array 0x0016 6 [:enum {6 "Goomba"}]] (:all field)))
    (is (= [:struct 0x0016 [:a [:enum {6 "Goomba"}] :b :u8]] (:pair field)))
    (is (= #{0 1 2 9} (:empty (second (:table field)))))
    (is (= [[0x0016 {6 [0 8 16 16]}]] (:boxes objects)))
    (is (= [[0x0747 #{1 2 3} 0]] (:stops objects)))))

(deftest installing
  (try
    (lens-file/install! file)
    (is (= ["Enemies" "Rev 1 only"] (map :name (remove #(= :any (:matched-by %)) (lens/lenses-for {:sha1 two})))))
    (is (= ["Letters"] (map :name (text-table/tables-for {:sha1 one}))))
    (is (some #{{:sha1 one :title "A game"}} (lens/known-games)))
    (finally
      (doseq [[rom n] [[one "Enemies"] [two "Enemies"] [two "Rev 1 only"]]] (lens/unregister! rom n)))))

(deftest a-file-the-user-opened
  (let [mine {:roms {one "My game"}
              :tables {:letters [:runs {0 "XYZ"}]}
              :text-tables [{:name "Letters" :table :letters}]
              :lenses [{:name "Extra" :fields [[:b [:u8 2]]]}
                       {:name "Enemies" :fields [[:a [:u8 1]]]}]}
        names #(map (juxt :name :file) (remove (comp #{:any} :matched-by) (lens/lenses-for {:sha1 one})))
        letters #(:table (first (text-table/tables-for {:sha1 one})))]
    (try
      (lens-file/install! file)
      (lens-file/install! mine "mine.edn")
      (testing "comes first, and in place of what has the same name"
        (is (= [["Extra" "mine.edn"] ["Enemies" "mine.edn"]] (names)))
        (is (= [[:a [:u8 1]]] (:fields (second (lens/lenses-for {:sha1 one})))))
        (is (= {0 "X" 1 "Y" 2 "Z"} (letters)))
        (is (some #{{:sha1 one :title "A game"}} (lens/known-games)) "it doesn't rename a game we know"))
      (testing "even if the other is registered again (after a hot reload)"
        (lens-file/install! file)
        (is (= [["Extra" "mine.edn"] ["Enemies" "mine.edn"]] (names))))
      (testing "the last opened wins, if two are the same"
        (lens-file/install! (update mine :lenses subvec 1) "another.edn")
        (is (= [["Extra" "mine.edn"] ["Enemies" "another.edn"]] (names)))
        (lens-file/remove! "another.edn")
        (is (= [["Extra" "mine.edn"] ["Enemies" "mine.edn"]] (names))))
      (testing "until it's closed"
        (lens-file/remove! "mine.edn")
        (is (= [["Enemies" nil]] (names)))
        (is (= "A" (get (letters) 0x0A))))
      (testing "and a game that only it knew is forgotten"
        (let [other (apply str (repeat 40 "3"))
              known? (fn [] (some #(= other (:sha1 %)) (lens/known-games)))]
          (lens-file/install! (assoc mine :roms {other "Another"}) "mine.edn")
          (is (known?))
          (lens-file/remove! "mine.edn")
          (is (not (known?)))))
      (finally
        (doseq [[rom n] [[one "Enemies"] [two "Enemies"] [two "Rev 1 only"]]] (lens/unregister! rom n))))))

(deftest starting-one
  (let [file (lens-file/read-text (lens-file/starter one "A \"quoted\" game"))]
    (is (lens-file/lens-file? file))
    (is (nil? (lens-schema/problems file)))
    (is (= {one "A \"quoted\" game"} (:roms file)))))

(deftest what-is-wrong
  (let [problem (fn [path x] (str/join "\n" (lens-schema/problems (assoc-in file path x))))
        field #(problem [:lenses 0 :fields 0 1] %)]
    (testing "says where, and what"
      (is (= "Enemies, :first-one: isn't a kind of field that can go here: :fn" (field [:fn "(js/alert 1)"])))
      (is (str/includes? (field [:u8 0x2002]) "should be an address in RAM"))
      (is (= "There's nothing called :enemys in :tables" (field [:enum 0x0016 :enemys]))))
    (testing "nothing enormous"
      (is (seq (field [:array 0x0016 1000000000 :u8])))
      (is (seq (field [:table {:slots 1000000000 :columns [[:x [:u8 1]]]}]))))
    (testing "things that only make sense in a table, or on the cartridge"
      (is (seq (field [:slot])))
      (is (seq (field [:rom [:rom [:u8 1]]])))
      (is (= "" (field [:rom [:u8 0x1F000]]))))
    (is (seq (field [:adjust {:divide 0} [:u8 1]])))
    (is (seq (field [:table {:slots [6 1] :columns [[:x [:u8 1]]]}])))
    (is (seq (field [:struct 0x0016 [:a [:text 1 2 {}]]])))
    (is (seq (field "[:u8 1]")))
    (is (str/includes? (problem [:lenses 0 :fields 1 0] :first-one) "two with the same name"))
    (is (= "Enemies, :feilds: isn't one of the names that can go here (is it misspelled?)" (problem [:lenses 0 :feilds] [])))
    (is (= [":roms: is missing"] (lens-schema/problems (dissoc file :roms))))
    (is (= ["The file: should be pairs in { }"] (lens-schema/problems "hello")))
    (is (= ":lenses: should be a list in [ ]" (problem [:lenses] {})))
    (is (seq (problem [:roms] {"not a hash" "A game"})))
    (doseq [nonsense [nil 1 "" [] {} {:lenses nil}]]
      (is (seq (lens-schema/problems nonsense))))))

(deftest a-lens-as-a-file
  (testing "what `source` writes can be read back"
    (doseq [[game f] lenses/files
            {:keys [rom name fields objects] :as l} (:lenses (lens-file/entries f))]
      (let [again (lens-file/read-text (lens/source l))]
        (testing (str game ", " name)
          (is (nil? (lens-schema/problems again)))
          (is (= [{:rom rom :name name :fields fields :objects objects}]
                 (map #(select-keys (merge {:objects nil} %) [:rom :name :fields :objects])
                      (:lenses (lens-file/entries again)))))))))
  (let [src (lens/source {:rom "game.nes" :name "Player"
                          :fields [[:lives [:u8 0x075A]]
                                   [:pos [:struct 0x86 [:x :u8 :y :u8]]]
                                   [:x [:adjust {:plus 1} [:split 0x86 0x6D]]]
                                   [:f [:fn identity]]
                                   [:last [:u8 1]]]}
                         one)]
    (is (str/includes? src (str "{:roms {\"" one "\"")))
    (is (str/includes? src "[:lives [:u8 0x075A]]"))
    (is (str/includes? src "[:pos [:struct 0x0086 [:x :u8 :y :u8]]]"))
    (is (str/includes? src "[:x [:adjust {:plus 1} [:split 0x0086 0x006D]]]"))
    (is (str/includes? src "; :f is computed by a function"))
    (is (= [:lives :pos :x :last] (map first (:fields (first (:lenses (lens-file/read-text src)))))))))
