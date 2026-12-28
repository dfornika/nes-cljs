(ns nes.app.rewind.immune
  "Things that don't rewind, as in the game Braid. Choose some of the game's
  objects (nes.inspect.objects), and when everything else goes back in time
  (nes.app.rewind) they stay as they are now: where they are, how fast
  they're going, and dead if they're dead.

  They're followed as the game plays (nes.inspect.objects/follow). When one
  has gone and something new turns up in its slot, that isn't the one that
  was chosen, so it's let go. So are they all in the next level."
  (:require [nes.app.state :refer [db]]
            [nes.emulator :as emu]
            [nes.inspect.objects :as objects]
            [nes.inspect.snapshot :as snapshot]
            [reagent.core :as r]))

;; {slot {:name "Goomba" :values [[address value] ...]}}, and what else
;; nes.inspect.objects/choose and /follow say about it
(defonce chosen (r/atom {}))

;; Are all the objects outlined, to choose from? (It can stay on while playing)
(defonce choosing? (r/atom false))

(defn clear! "Nothing is immune." [] (reset! chosen {}))

(defn- spec [] (objects/objects-for (:rom @db)))

(defn possible?
  "Can this game's objects be chosen? Only if a lens says where they are, and
  the game can be rewound."
  [e]
  (and (some? e) (satisfies? emu/SaveState e) (some? (spec))))

(defn shown?
  "Is anything outlined on the screen?"
  []
  (or @choosing? (seq @chosen)))

(defn on-screen
  "The objects on the screen now (see nes.inspect.objects/on-screen)."
  [e]
  (when (possible? e) (objects/on-screen (spec) (snapshot/live e))))

(defn toggle!
  "Make `object` immune, or not if it was."
  [e {:keys [slot name]}]
  (swap! chosen (fn [c]
                  (if (contains? c slot)
                    (dissoc c slot)
                    (assoc c slot (objects/choose (spec) (snapshot/live e) slot name))))))

(defn choose-at!
  "The screen was tapped at (`x`, `y`): `toggle!` what's there, if anything
  is within `reach` pixels."
  [e x y reach]
  (when-let [object (objects/nearest (on-screen e) x y reach)]
    (toggle! e object)))

(defn notice!
  "`e` has just played a frame: see what's become of the ones chosen."
  [e]
  (when (seq @chosen)
    (reset! chosen (objects/follow (spec) (snapshot/live e) @chosen))))

(defn keeping
  "All there is to know about the ones chosen, as they are now: [[address
  value] ...], for nes.app.rewind/move!."
  []
  (into [] (mapcat :values) (vals @chosen)))

(defn put-back
  "What `chosen` is once the game has gone to another moment, `s`, and their
  `:values` have been put into it. They're there again, if they were away. If
  it's in another level, they've come along."
  [spec s chosen]
  (if (objects/playing? spec s)
    (update-vals chosen #(-> % (dissoc :away?) (assoc :level (objects/which-level spec s))))
    chosen))

(defn moved!
  "`e` has gone to another moment, and what's in `keeping` was put there."
  [e]
  (when (seq @chosen)
    (reset! chosen (put-back (spec) (snapshot/live e) @chosen))))
