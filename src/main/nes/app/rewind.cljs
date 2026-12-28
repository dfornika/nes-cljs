(ns nes.app.rewind
  "Going back through the game: a saved state for every frame of the last
  minute (see nes.save-state), and moving about in them.

  `remember!` is called after each frame. `move!` goes back or forward some
  frames, showing the picture there. Nothing is lost by going back until the
  game plays on from there: then what came after is forgotten, as the game
  is about to do something else.

  Only our own console can do this. On jsnes there's no history, so `move!`
  has nowhere to go.

  ## Where the pictures come from

  A picture is ten times the size of everything else in a state, so states
  are kept without them. But a console does the same thing again from the same
  state, so to show a frame, we go to the one before it, press the same
  buttons and run it again. That's done on a copy of the console (the
  `viewer`), which has no sound, breakpoints or code log to disturb. The real
  console is put straight into the state.

  Where the game was changed between two frames (Reset, a poke, another
  state restored) running it again wouldn't show the same thing, so the state
  after that does keep its picture (`jumped!`).

  ## What doesn't go back

  `move!` can be told to keep some of the game's memory as it is now
  (nes.app.rewind.immune says which): it's put back after the rest has moved. The
  history isn't changed by that until the game plays on, and then only the
  moment it plays on from. To see it on the screen takes one more frame of
  running: a game works out in one frame the sprites that the PPU draws in
  the next.

  ## What's pressed

  `press!` and `squeeze!` say which rewind controls are being used, and
  `speed` how fast that means going (nes.app.shuttle). nes.app.console asks
  on every tick, and calls `move!`."
  (:require [nes.app.shuttle :as shuttle]
            [nes.emulator :as emu]
            [nes.save-state :as save-state]
            [reagent.core :as r]))

(def frames-kept "About a minute: 12 to 30 MB for the games measured." 3600)

;; The states, oldest first (a JS array: 60 a second go in, and as many drop
;; off the other end)
(defonce ^:private history (atom #js []))
;; Where we are in it, or nil when the game is past the end, playing on
(defonce ^:private position (atom nil))
;; The state the console was put in there, if that isn't the one in the
;; history, as something was kept from the present
(defonce ^:private landed (atom nil))
(defonce ^:private viewer (atom nil))
(defonce ^:private jumped? (atom false))

;; For the page to show while moving: {:speed :frames-back}, or nil
(defonce status (r/atom nil))

(defn available?
  "Can `e` (an emulator, or nil) be rewound?"
  [e]
  (and (some? e) (satisfies? emu/SaveState e)))

(defn clear!
  "Forget everything: another game, or the program itself has changed."
  []
  (reset! history #js [])
  (reset! position nil)
  (reset! landed nil)
  (reset! viewer nil)
  (reset! jumped? false)
  (reset! status nil))

(defn jumped!
  "The game has been changed by something other than playing."
  []
  (reset! jumped? true)
  (reset! viewer nil))

(defn- now-at
  "Which state of `h` the console is at, or the one after, if it has gone on
  part of a frame since."
  [e ^js h]
  (let [last-at (or @position (dec (.-length h)))]
    (if (and (>= last-at 0)
             (== (save-state/cycles (aget h last-at)) (:cycles (emu/cpu-state e))))
      last-at
      (inc last-at))))

(defn remember!
  "`e` has just finished a frame."
  [e]
  (when (available? e)
    (let [^js h @history]
      (when-let [at @position]
        ;; it played on from here, so what used to come next won't
        (set! (.-length h) (inc at))
        (when-let [state @landed] (aset h at state))
        (reset! landed nil)
        (reset! position nil)
        (reset! viewer nil))
      (let [before (when (pos? (.-length h)) (aget h (dec (.-length h))))
            follows? (and before (not @jumped?)
                          (== (inc (save-state/frame before)) (:frame (emu/ppu-state e))))]
        (.push h (emu/save-state e {:since before :picture? (not follows?)}))
        (reset! jumped? false)
        (when (> (.-length h) frames-kept) (.shift h))))))

(defn- first-shown
  "The oldest state we can show: the very oldest needs a picture of its own."
  [^js h]
  (if (and (pos? (.-length h)) (nil? (:picture (aget h 0)))) 1 0))

(defn- leading-to
  "The states to run through to draw the picture at `i` of `h`: the one
  before, and the one before that if we're `keeping?` something."
  [^js h i keeping?]
  (let [state (aget h i)]
    (if (:picture state)
      [state]
      (let [before (aget h (dec i))]
        (if (and keeping? (> i 1) (not (:picture before)))
          [(aget h (- i 2)) before state]
          [before state])))))

(defn move!
  "Move `n` frames, forward or (if negative) back, as far as there are any,
  and show the picture there with `show!` (called with its pixels). `kept`,
  [[address value] ...], is what to put in the console's memory there: what
  isn't to go back. Returns true if that's somewhere else."
  [e n show! kept]
  (let [^js h @history
        at (when (available? e) (now-at e h))
        to (when at (-> (+ at n) (min (dec (.-length h))) (max (first-shown h))))]
    (when (and to (< -1 to (.-length h)) (if (neg? n) (< to at) (> to at)))
      (let [state (aget h to)
            v (or @viewer (reset! viewer (emu/fork e)))]
        (show! (emu/replay! v (leading-to h to (seq kept)) kept))
        (emu/restore-state! e (dissoc state :picture))
        (doseq [[addr value] kept] (emu/cpu-poke! e addr value))
        (reset! landed (when (seq kept)
                         (assoc (emu/save-state e {:since state :picture? false})
                                :picture (:picture state))))
        (reset! position to)
        true))))

(defn frames-back
  "How many frames before the last one played we are."
  []
  (if-let [at @position] (- (dec (.-length ^js @history)) at) 0))

;; ---------------------------------------------------------------------------
;; What's pressed

;; {:keys {[source way] since-ms}, :triggers {way {:depth :since}}}; a way is
;; :back or :forward
(defonce ^:private pressed (atom {}))

(defn press!
  "A key or a button on the page, called `source`, that means `way` (:back or
  :forward) is now down, or up."
  [source way down?]
  (swap! pressed update :keys
         (fn [ks]
           (cond
             (not down?) (dissoc ks [source way])
             ;; a key held down says so over and over
             (contains? ks [source way]) ks
             :else (assoc ks [source way] (js/performance.now))))))

(defn squeeze!
  "How far the gamepad's triggers are pressed: {:back 0-1 :forward 0-1}, or
  nil for one that isn't."
  [depths]
  (let [before (:triggers @pressed)
        now (into {} (for [[way depth] depths :when depth]
                       [way {:depth depth :since (or (get-in before [way :since]) (js/performance.now))}]))]
    (when (not= now before)
      (swap! pressed assoc :triggers now))))

(defn let-go! [] (reset! pressed {}))

(defn speed
  "How fast to go, for what's pressed at time `now` (see nes.app.shuttle)."
  [now live?]
  (let [{ks :keys triggers :triggers} @pressed
        control (fn [way]
                  (or (get triggers way)
                      (when-let [times (seq (for [[[_ w] t] ks :when (= w way)] t))]
                        {:since (apply min times)})))]
    (shuttle/speed {:back (control :back) :forward (control :forward)} now live?)))
