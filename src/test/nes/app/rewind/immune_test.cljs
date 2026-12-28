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
