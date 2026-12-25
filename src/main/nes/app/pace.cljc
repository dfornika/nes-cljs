(ns nes.app.pace
  "Is the game keeping up with real time?

  A slow device can't always run a console's frames as fast as they should
  come, and then the game plays in slow motion. This works out how fast it's
  really going, from how many frames the page ran and how long that took,
  so the page can say so and offer something quicker.

  `note` takes what's been seen so far (nil to begin with) and gives it back
  with one more look added. It decides over a few seconds, and only after
  the first of them: a browser runs new code slowly until it has warmed up.")

(def full-speed "Frames a second on an NES." 60.0988)

(def ^:private window-ms "How long to count frames for before deciding." 3000)

(def ^:private slow-below
  "Slow means below this part of full speed, for two windows running."
  0.85)

(def ^:private gap-ms
  "Longer than this between two looks, and the page wasn't being shown (or
  was busy with something else): that's not the game being slow."
  500)

(defn note
  "At time `now` (ms), `frames` more have been run. Returns the new state;
  its :fps is how fast the last window went, and :slow? whether the game
  isn't keeping up (once true, it stays true)."
  [{:keys [last from ran windows slow-windows] :as state} now frames]
  (if (or (nil? last) (> (- now last) gap-ms))
    ;; the beginning, or a gap: start counting again from here
    (assoc state :last now :from now :ran 0 :windows (or windows 0) :slow-windows 0)
    (let [ran (+ ran frames)
          took (- now from)]
      (if (< took window-ms)
        (assoc state :last now :ran ran)
        (let [fps (/ (* 1000.0 ran) took)
              warmed-up? (pos? windows)
              n (if (and warmed-up? (< fps (* slow-below full-speed))) (inc slow-windows) 0)]
          (assoc state :last now :from now :ran 0 :fps fps
                 :windows (inc windows) :slow-windows n
                 :slow? (or (:slow? state) (>= n 2))))))))
