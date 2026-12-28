(ns nes.app.rewind.immune
  "Things that don't rewind, as in the game Braid. Choose some of the game's
  objects (nes.inspect.objects), and when everything else goes back in time
  (nes.app.rewind) they stay as they are now: where they are, how fast
  they're going, and dead if they're dead.

  They're followed as the game plays (nes.inspect.objects/follow). When one
  has gone and something new turns up in its slot, that isn't the one that
  was chosen, so it's let go. So are they all in the next level.

  Or everything can be immune, whatever turns up (`everything?`), so that
  only the player goes back, and the level. Then it's the exceptions that are
  chosen, and followed. An empty slot is kept empty too: that's how what's
  dead stays dead."
  (:require [nes.app.state :refer [db]]
            [nes.emulator :as emu]
            [nes.inspect.objects :as objects]
            [nes.inspect.snapshot :as snapshot]
            [reagent.core :as r]))

;; {slot {:name "Goomba" :values [[address value] ...]}}, and what else
;; nes.inspect.objects/choose and /follow say about it
(defonce chosen (r/atom {}))

;; Is everything immune, but for the exceptions?
(defonce everything? (r/atom false))

;; When everything's immune, what rewinds all the same: like `chosen`
(defonce exceptions (r/atom {}))

;; And all about the rest, as last seen: {slot [[address value] ...]}. Not for
;; showing, and it changes with every frame, so it's not a Reagent atom
(defonce ^:private world (atom {}))

;; Are the objects outlined, to tap? (It can stay on while playing)
(defonce choosing? (r/atom false))

(defn clear!
  "Nothing is immune, and nothing can be tapped."
  []
  (run! #(reset! % false) [everything? choosing?])
  (run! #(reset! % {}) [chosen exceptions world]))

(defn- spec [] (objects/objects-for (:rom @db)))

(defn possible?
  "Can this game's objects be chosen? Only if a lens says where they are, and
  the game can be rewound."
  [e]
  (and (some? e) (satisfies? emu/SaveState e) (some? (spec))))

(defn on-screen
  "The objects on the screen now (see nes.inspect.objects/on-screen). None
  while a level loads: they may be in their slots, but they aren't drawn."
  [e]
  (when (possible? e)
    (let [s (snapshot/live e)]
      (when (objects/playing? (spec) s) (objects/on-screen (spec) s)))))

(defn all-but
  "All about every slot of `spec` that isn't in `exceptions`, for `world`. If
  no level is being played, it's `world` as it was."
  [spec s exceptions world]
  (if (objects/playing? spec s)
    (into {} (for [i (range (:slots spec))
                   :when (not (contains? exceptions i))]
               [i (objects/values spec s i)]))
    (apply dissoc world (keys exceptions))))

(defn- look-round! [e]
  (swap! world #(all-but (spec) (snapshot/live e) @exceptions %)))

(def modes
  "What rewinds, as the page offers it: [id, words, everything is immune?,
  things can be tapped?]."
  [[:everything "everything" false false]
   [:but-tapped "all but what I tap" false true]
   [:me "only me" true false]
   [:me-and-tapped "only me and what I tap" true true]])

(defn mode
  "Which of `modes` it is now."
  []
  (some (fn [[id _ all? tap?]] (when (= [all? tap?] [@everything? @choosing?]) id)) modes))

(defn use-mode!
  "Change to the one of `modes` called `id`. What was tapped before is
  forgotten."
  [e id]
  (let [[_ _ all? tap?] (some #(when (= id (first %)) %) modes)]
    (clear!)
    (reset! everything? all?)
    (reset! choosing? tap?)
    (when all? (look-round! e))))

(defn picked
  "The atom with the ones picked out by tapping: those that are immune, or if
  everything is, those that aren't."
  []
  (if @everything? exceptions chosen))

(defn toggle!
  "Make `object` immune, or not if it was."
  [e {:keys [slot name]}]
  (swap! (picked) (fn [c]
                    (if (contains? c slot)
                      (dissoc c slot)
                      (assoc c slot (objects/choose (spec) (snapshot/live e) slot name)))))
  (when @everything? (look-round! e)))

(defn choose-at!
  "The screen was tapped at (`x`, `y`): `toggle!` what's there, if anything
  is within `reach` pixels."
  [e x y reach]
  (when-let [object (objects/nearest (on-screen e) x y reach)]
    (toggle! e object)))

(defn notice!
  "`e` has just played a frame: see what's become of the ones chosen."
  [e]
  (let [picked (picked)]
    (when (seq @picked)
      (reset! picked (objects/follow (spec) (snapshot/live e) @picked))))
  (when @everything? (look-round! e)))

(defn keeping
  "All there is to know about what's immune, as it is now: [[address value]
  ...], for nes.app.rewind/move!."
  []
  (if @everything?
    (into [] cat (vals @world))
    (into [] (mapcat :values) (vals @chosen))))

(defn put-back
  "What `chosen` is once the game has gone to another moment, `s`, and their
  `:values` have been put into it. They're there again, if they were away. If
  it's in another level, they've come along."
  [spec s chosen]
  (if (objects/playing? spec s)
    (update-vals chosen #(-> % (dissoc :away?) (assoc :level (objects/which-level spec s))))
    chosen))

(defn went-too
  "What `exceptions` is once the game has gone to another moment, `s`, and
  they with it. One that isn't there any more (or not yet) is `:gone?`, but
  may be back if the game goes on to another moment still."
  [spec s exceptions]
  (if (objects/playing? spec s)
    (into {} (for [[slot object] exceptions]
               [slot (objects/find-again spec s slot object)]))
    exceptions))

(defn moved!
  "`e` has gone to another moment, and what's in `keeping` was put there."
  [e]
  (let [picked (picked)]
    (when (seq @picked)
      (swap! picked #((if @everything? went-too put-back) (spec) (snapshot/live e) %)))))
