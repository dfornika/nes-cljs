(ns nes.app.meter
  "How the emulator is doing, as numbers to show: frames a second, how long
  each one takes to work out, and how often the display asks for one.

  `note` is given each tick of the run loop (one for each time the display
  refreshes) and adds it up. Once a second it has a new `:reading`. (To decide
  whether a device is too slow, nes.app.pace takes longer, and more care.)")

(def ^:private window-ms "How long to count for." 1000)

(defn- reading
  [{:keys [ticks times]} took]
  (let [frames (count times)
        busy (reduce + 0.0 times)]
    {:fps (/ (* 1000.0 frames) took)
     ;; ms to work out a frame, and the longest (nil if there weren't any)
     :frame-ms (when (pos? frames) (/ busy frames))
     :worst-ms (when (pos? frames) (reduce max times))
     ;; the part of the time that's spent on that: at 1, there's none to spare
     :load (/ busy took)
     :display-hz (/ (* 1000.0 ticks) took)}))

(defn note
  "The display refreshed at time `now` (ms), and we ran some frames, which took
  `times` (ms each; there may be none). `state` is what the last call returned,
  or nil to start counting: the first tick only says when that was."
  [{:keys [from] :as state} now times]
  (if (nil? from)
    {:from now :ticks 0 :times []}
    (let [{:keys [ticks times] :as state} (-> state (update :ticks inc) (update :times into times))
          took (- now from)]
      (if (< took window-ms)
        state
        {:from now :ticks 0 :times [] :reading (reading {:ticks ticks :times times} took)}))))
