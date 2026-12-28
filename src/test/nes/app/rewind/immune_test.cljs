(ns nes.app.rewind.immune-test
  "What happens to the objects chosen when the game goes to another moment.
  (Following them as it plays is in nes.inspect.objects-test.)"
  (:require [cljs.test :refer [deftest is testing]]
            [nes.app.rewind.immune :as immune]
            [nes.inspect.lenses.smb :as smb]
            [nes.inspect.objects :as objects]))

(defn- with [s & addr-values] (update s :ram #(apply assoc % addr-values)))

(def ^:private level
  "In a level, with a Goomba in slot 0."
  (with {:ram (vec (repeat 0x800 0))} 0x0772 3, 0x000F 1, 0x0016 6, 0x0087 100, 0x00CF 184))

(def ^:private chosen {0 (objects/choose smb/objects level 0 "Goomba")})

(defn- step [chosen s] (objects/follow smb/objects s chosen))

(deftest back-from-a-level-that-was-loaded-again
  (let [loading (with level 0x0772 0, 0x000F 0, 0x0087 0)
        away (-> chosen (step loading) (step (with loading 0x0772 3)))]
    (is (get-in away [0 :away?]))
    (is (get-in (immune/put-back smb/objects loading away) [0 :away?]) "not while it's still loading")
    (let [back (immune/put-back smb/objects level away)]
      (is (= chosen back))
      (is (= chosen (step back level)) "and it's followed again"))))

(deftest to-another-level
  (let [other (with level 0x074F 7)]
    (is (= {} (step chosen other)) "playing on into one, it's left behind")
    (is (contains? (step (immune/put-back smb/objects other chosen) other) 0) "rewinding into one, it comes along")))

(deftest everything-but
  (let [level (with level 0x0010 1, 0x0017 0, 0x0088 200, 0x00D0 184)     ; and a Koopa in slot 1
        exceptions {1 (objects/choose smb/objects level 1 "green Koopa")}
        world (immune/all-but smb/objects level exceptions {})]
    (is (= #{0 2 3 4 5} (set (keys world))) "all but the Koopa, and the empty slots too")
    (is (some #{[0x0087 100]} (world 0)))
    (is (some #{[0x0011 0]} (world 2)) "empty is something to keep")
    (testing "what turns up later is immune too"
      (let [later (with level 0x0011 1, 0x0089 250)]
        (is (some #{[0x0089 250]} ((immune/all-but smb/objects later exceptions world) 2)))))
    (testing "while a level loads, it's as it was last seen"
      (is (= world (immune/all-but smb/objects (with level 0x0772 0, 0x000F 0) exceptions world))))))

(deftest exceptions-go-too
  (let [goomba {0 (objects/choose smb/objects level 0 "Goomba")}
        went #(immune/went-too smb/objects %2 %1)
        squashed (step goomba (with level 0x000F 0))]
    (is (get-in squashed [0 :gone?]))
    (is (= goomba (went squashed level)) "back to before it was squashed")
    (testing "before it was there"
      (let [before (went goomba (with level 0x000F 0))]
        (is (get-in before [0 :gone?]))
        (is (= goomba (went before level)) "and forward again")))
    (testing "to when something else was in its slot"
      (let [other (with level 0x0016 0x2E, 0x006E 5)
            went (went goomba other)]
        (is (get-in went [0 :gone?]))
        (is (= {} (step went other)) "playing on from there, it's let go")))))

(deftest going-on-meanwhile
  (let [level (with level 0x0010 1, 0x0017 0, 0x0088 200, 0x00D0 184)     ; and a Koopa in slot 1
        immune {:chosen (assoc chosen 1 (objects/choose smb/objects level 1 "green Koopa"))
                :world (immune/all-but smb/objects level {} {})}
        later (with level 0x0087 99, 0x0088 199, 0x0011 1, 0x0089 50)
        at (fn [values addr] (get (into {} values) addr))]
    (testing "those that moved have moved, and the others stay as they were"
      (let [{:keys [chosen world]} (immune/after-a-frame smb/objects later [0] immune)]
        (is (= [99 200] [(at (:values (chosen 0)) 0x0087) (at (:values (chosen 1)) 0x0088)]))
        (is (= [99 200] [(at (world 0) 0x0087) (at (world 1) 0x0088)]))
        (is (= 0 (at (world 2) 0x0011)) "and an empty slot stays empty, whatever turned up")))
    (testing "squashed from the past"
      (is (get-in (immune/after-a-frame smb/objects (with level 0x000F 0) [0] immune) [:chosen 0 :gone?])))
    (testing "not while a level loads"
      (is (= immune (immune/after-a-frame smb/objects (with later 0x0772 0) [0] immune))))))
