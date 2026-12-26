(ns nes.app.bus-monitor
  "Watching the CPU's bus, for the Schematic tab: what happened on it since
  the last look, and a rolling log of the I/O registers it read and wrote.
  Off unless the Schematic tab turns it on, since it slows the game down.
  The Schematic tab only turns it on if the user has switched its live
  traffic on (`live?`), which is off at first and remembered between
  visits: on slower phones the live view can make the game unplayable.

  Most of the cost is drawing the page, not watching the bus. So the log,
  80 lines of it, is only updated a couple of times a second while the
  game runs (`log-interval-ms`), which is faster than anyone can read it.

  The setting is kept for games loaded later: nes.app.console calls
  `attach!` on each new emulator."
  (:require [reagent.core :as r]
            [nes.app.current :as current]
            [nes.app.state :refer [db]]
            [nes.emulator :as emu]))

(defonce ^:private on (atom false))

;; What happened on the bus since the previous sample, and the log.
(defonce bus-activity (r/atom nil))
(defonce bus-log (r/atom []))
(def ^:private bus-log-size 200)
(def ^:private log-interval-ms 500)

;; Accesses waiting to go in the log, and when it was last updated.
(defonce ^:private waiting (atom {:events [] :at 0}))
(defonce ^:private last-sample-ms (atom nil))

(def ^:private storage-key "nes-cljs.schematic-live")

(defonce live?
  ;; Has the user switched the Schematic's live traffic on?
  (r/atom (try (= "on" (.getItem js/localStorage storage-key))
               (catch :default _ false))))

(defn on?
  "Is the bus being watched?"
  []
  @on)

(defn monitor-bus!
  "Turn bus monitoring on or off, now and for games loaded later."
  [on?]
  (reset! on on?)
  (reset! last-sample-ms nil)
  (when-let [e (current/emulator-instance)] (emu/monitor-bus! e on?)))

(defn attach!
  "A new emulator `e` has just been made: watch its bus if monitoring is
  on, and start the log again."
  [e]
  (emu/monitor-bus! e @on)
  (reset! waiting {:events [] :at 0})
  (reset! bus-log [])
  (reset! bus-activity nil))

(defn- newest
  "The last `bus-log-size` of a vector."
  [v]
  (if (> (count v) bus-log-size) (vec (take-last bus-log-size v)) v))

(defn- log!
  "Add `events` to the log, now or (while the game's running) soon."
  [events now]
  (swap! waiting update :events #(newest (into % events)))
  (let [{:keys [events at]} @waiting]
    (when (and (seq events)
               (or (not= :running (:status @db)) (>= (- now at) log-interval-ms)))
      (reset! waiting {:events [] :at now})
      (swap! bus-log #(newest (into % events))))))

(defn discard!
  "Throw away what's happened on the bus so far, so the next sample covers
  only what happens from now on (one step taken while paused)."
  []
  (when-let [e (and @on (current/emulator-instance))]
    (emu/take-bus-activity! e)))

(defn sample!
  "If monitoring is on, collect the bus activity since the last sample.
  `kind` is :step if it covers exactly one step taken while paused,
  otherwise :tick."
  [kind]
  (when-let [e (and @on (current/emulator-instance))]
    (when-let [activity (emu/take-bus-activity! e)]
      (let [now (js/performance.now)
            elapsed (if-let [t @last-sample-ms] (- now t) 0)
            frame (:frame (emu/ppu-state e))]
        (reset! last-sample-ms now)
        (swap! bus-activity (fn [{:keys [sample] :or {sample 0}}]
                              (assoc activity :kind kind :elapsed-ms elapsed :sample (inc sample))))
        (log! (map #(assoc % :frame frame) (:events activity)) now)))))

(defn set-live!
  "Switch the Schematic's live traffic on or off, remember the choice, and
  start or stop watching the bus to match."
  [on?]
  (reset! live? on?)
  (try (.setItem js/localStorage storage-key (if on? "on" "off"))
       (catch :default _ nil))
  (monitor-bus! on?))
