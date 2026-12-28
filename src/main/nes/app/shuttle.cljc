(ns nes.app.shuttle
  "How fast to go through time, from what's being pressed: the speeds
  behind rewind and fast-forward. (On a video recorder, the ring you turned
  further to wind faster was the 'shuttle'.) Plain numbers in and out;
  nes.app.rewind does the moving.

  Speeds are in frames of the game per frame of real time: 1 is as fast as
  it was played, and negative is backwards.

  There are two kinds of control. A gamepad's trigger says how far it's
  pressed, 0 to 1, and that sets the speed. A key or a button on the page is
  only up or down, so the longer it's held, the faster it goes.")

(def slowest "As slow as a trigger goes: a frame at a time." 0.25)
(def fastest 8)
(def fastest-live "While the game runs on ahead: every frame has to be run." 4)

(def ^:private dead-zone
  "A trigger at rest may not read as quite 0."
  0.05)

(defn- power [base n]
  #?(:clj (Math/pow base n) :cljs (js/Math.pow base n)))

(defn depth
  "How far a trigger reading `v` is pressed, 0 to 1, or nil if it isn't."
  [v]
  (when (and v (> v dead-zone))
    (min 1.0 (/ (- v dead-zone) (- 1 dead-zone)))))

(defn- trigger-speed
  "Equal movements of the trigger multiply the speed equally, so there's as
  much room for creeping as for racing. As played is two fifths of the way."
  [d live?]
  (if live?
    (power fastest-live d)
    (* slowest (power (/ fastest slowest) d))))

(defn- held-speed
  "For a key held for `ms`: as played for a second, then twice as fast for
  each second more. (Or, ahead of a running game, twice as fast at once.)"
  [ms live?]
  (let [s (/ (max 0 ms) 1000)]
    (if live?
      (min fastest-live (power 2 (inc s)))
      (min fastest (power 2 (max 0 (dec s)))))))

(defn speed
  "The speed for what's being pressed, or 0 for nothing.

    :back :forward  what's pressed each way: nil, or {:since ms}, with
                    :depth 0-1 as well for a trigger. If it's both, the one
                    pressed last counts: so with one held you can press the
                    other to turn round, and let go of it to turn back.
    now             the time, in the same ms
    live?           is the game playing? Then forward means playing on
                    faster, rather than through frames already played."
  [{:keys [back forward]} now live?]
  (let [of (fn [{:keys [depth since]} live?]
             (if depth (trigger-speed depth live?) (held-speed (- now since) live?)))]
    (cond
      (and back (not (and forward (> (:since forward) (:since back))))) (- (of back false))
      forward (of forward live?)
      :else 0)))
