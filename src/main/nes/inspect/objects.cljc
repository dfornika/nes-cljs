(ns nes.inspect.objects
  "The things moving about in a game (enemies, lifts, power-ups), found by
  way of a lens, so that you can point at one on the screen.

  A sprite is only a drawing: the game makes it afresh every frame from the
  variables of whatever it's a drawing of. So to do something to a Goomba,
  we need its variables. Most games keep those in slots: a fixed number of
  things can be about at once, and there's a table for each variable, with
  one byte per slot. In Super Mario Bros. the six bytes from $0087 are how
  far across six enemies are, and the six from $00CF how far down.

  A lens (nes.inspect.lens) can say where those tables are, under
  `:objects`, which is only data:

    {:slots  6
     :in-use 0x000F                         ; not 0 when the slot has something in it
     :type   [0x0016 {6 \"Goomba\" ...}]      ; what it is, and names for the numbers
     :x      {:low 0x0087 :high 0x006E}     ; where it is (:high can be left out)
     :y      {:low 0x00CF}
     :camera {:x {:low 0x071C :high 0x071A}}  ; where the screen's corner is, if
                                            ; places are in the level, not on the screen
     :playing [[0x0772 #{3}]]               ; bytes, and what they are while a level is
                                            ; being played, not loaded (optional)
     :level  [0x075F 0x074E 0x074F]         ; bytes that together say which level it is, and
                                            ; don't change while it's played (optional)
     :clock  [0x0009]                       ; bytes that count frames, for things that
                                            ; happen every so often (optional)
     :stops  [[0x0747 (set (range 1 256)) 0]] ; bytes that make everything stand still (while
                                            ; the player grows, say), the values they have
                                            ; then, and one to let it go on (optional)
     :box    [0 0 16 24]                    ; what it covers on the screen: how far right
                                            ; and down of its place, how wide, how tall
     :boxes  [[0x0016 {6 [0 8 16 16] ...}]] ; tables that say which have other boxes (the
                                            ; first with an answer counts; optional)
     :bytes  [0x000F 0x0016 ...]}           ; every table: all there is to know about one.
                                            ; [0x06A6 5] is for one that only the first 5
                                            ; slots have

  Addresses are the first slot's. The next slot's is one more, and so on."
  (:require [nes.inspect.lens :as lens]
            [nes.inspect.snapshot :as snapshot]))

(defn objects-for
  "What the lenses for `rom` (as in the app db) say about its objects, or nil."
  [rom]
  (some :objects (lens/lenses-for rom)))

(defn- place
  "The number in slot `i` of {:low :high}, tables of a number's two bytes."
  [s {:keys [low high]} i]
  (+ (snapshot/cpu-byte s (+ low i))
     (if high (* 256 (snapshot/cpu-byte s (+ high i))) 0)))

(defn in-use?
  "Is there anything in slot `i`?"
  [{:keys [in-use]} s i]
  (pos? (snapshot/cpu-byte s (+ in-use i))))

(defn- box-of
  "What the thing in slot `i` covers, as :box above."
  [{:keys [box boxes]} s i]
  (or (some (fn [[addr by-value]] (get by-value (snapshot/cpu-byte s (+ addr i)))) boxes)
      box))

(defn in-slot
  "What's in slot `i` of `spec` (see above), in snapshot `s`: {:slot :name
  :x :y :w :h}, the place being on the screen (or off the edge of it). nil
  if there's nothing."
  [{:keys [type x y camera] :as spec} s i]
  (when (in-use? spec s i)
    (let [[type-addr names] type
          [right down w h] (box-of spec s i)
          kind (snapshot/cpu-byte s (+ type-addr i))
          corner (fn [axis] (if-let [at (get camera axis)] (place s at 0) 0))]
      {:slot i
       :name (get names kind (str "object " kind))
       :x (- (+ (place s x i) right) (corner :x))
       :y (- (+ (place s y i) down) (corner :y))
       :w w :h h})))

(defn on-screen
  "Everything that's at least partly on the screen."
  [spec s]
  (vec (for [i (range (:slots spec))
             :let [{:keys [x y w h] :as o} (in-slot spec s i)]
             :when (and o (< (- w) x 256) (< (- h) y 240))]
         o)))

(defn nearest
  "Which of `objects` is at (or nearest to) a point on the screen, if any is
  within `reach` pixels: a finger covers more than a Goomba."
  [objects px py reach]
  (let [outside (fn [p from size] (max 0 (- from p) (- p (+ from size))))
        middle (fn [p from size] (abs (- p (+ from (/ size 2)))))
        far (fn [{:keys [x y w h]}] (max (outside px x w) (outside py y h)))]
    (->> objects
         (filter #(<= (far %) reach))
         (sort-by (fn [{:keys [x y w h] :as o}] [(far o) (+ (middle px x w) (middle py y h))]))
         first)))

(defn addresses
  "Where everything about slot `i` is kept."
  [{:keys [bytes]} i]
  (into [] (keep (fn [table]
                   (if (vector? table)
                     (let [[addr n] table] (when (< i n) (+ addr i)))
                     (+ table i))))
        bytes))

(defn values
  "Everything about slot `i`, as it is now: [[address value] ...]."
  [spec s i]
  (mapv (fn [addr] [addr (snapshot/cpu-byte s addr)]) (addresses spec i)))

;; ---------------------------------------------------------------------------
;; Keeping track of some of them
;;
;; All the game knows about is slots, so to follow one Goomba takes some care:
;; it may be squashed, and something else turn up in its slot, or take the
;; slot over while it's still there. Or the level may be loaded again, which
;; empties every slot. That's not the Goomba's doing, so it isn't gone, only
;; `:away?`, and `:values` has the last we saw of it. But in another level,
;; it's left behind.

(defn playing?
  "Is a level being played, as opposed to loaded?"
  [{:keys [playing]} s]
  (every? (fn [[addr values]] (contains? values (snapshot/cpu-byte s addr))) playing))

(defn to-go-on
  "If everything's standing still, as :stops says, what to put in the game's
  memory so that it isn't: [[address value] ...]. Otherwise nil."
  [{:keys [stops]} s]
  (seq (for [[addr stopped going] stops
             :when (contains? stopped (snapshot/cpu-byte s addr))]
         [addr going])))

(defn which-level
  "Which level it is, as a value to compare with another."
  [{:keys [level]} s]
  (mapv #(snapshot/cpu-byte s %) level))

(defn- seen
  "What we know of `object`, in slot `i`, now that it's as in `s`."
  [{:keys [x] :as spec} s i object]
  (assoc object :values (values spec s i) :across (place s x i) :level (which-level spec s)))

(defn choose
  "Start following what's in slot `i`, called `name`: a value for `follow`'s
  `chosen`."
  [spec s i name]
  (seen spec s i {:name name}))

(def ^:private leap
  "Nothing goes this many pixels sideways in one frame. (Up and down they
  might: some lifts leave by the top and come back at the bottom.)"
  64)

(defn find-again
  "`object` (see `choose`), which was in slot `i`, now that the game has gone
  to another moment, `s`, not far off. It's the same one if it's called the
  same or it's near where it was. If not, it's `:gone?`."
  [{:keys [x] :as spec} s i {:keys [name across] :as object}]
  (let [now (in-slot spec s i)]
    (if (and now (or (= name (:name now)) (<= (abs (- (place s x i) across)) leap)))
      (choose spec s i (:name now))
      (-> object (dissoc :away?) (assoc :gone? true)))))

(defn follow
  "What's become of the objects in `chosen`, {slot object} (see `choose`),
  now that the game has played one frame more, to `s`. Those that have
  something else in their slot, or were in another level, are left out.
  `:gone?` and `:away?` say that one isn't there."
  [{:keys [x] :as spec} s chosen]
  (if-not (playing? spec s)
    (update-vals chosen #(cond-> % (not (:gone? %)) (assoc :away? true)))
    (let [level (which-level spec s)]
      (reduce-kv (fn [out slot {:keys [gone? away? across] :as object}]
                   (let [there? (in-use? spec s slot)]
                     (cond
                       (not= level (:level object)) out
                       (and there? (or gone? away?)) out      ; another one, in its place
                       (and there? (> (abs (- (place s x slot) across)) leap)) out
                       away? (assoc out slot object)
                       there? (assoc out slot (seen spec s slot object))
                       :else (assoc out slot (assoc object :gone? true :values (values spec s slot))))))
                 {} chosen))))
