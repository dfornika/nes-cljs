(ns nes.app.performance
  "The performance readout over the screen: whether it's on (remembered between
  visits), and what it says. nes.app.console's run loop does the timing, and
  nes.app.meter the sums."
  (:require [nes.app.meter :as meter]
            [reagent.core :as r]))

(def ^:private storage-key "nes-cljs.performance")

(defonce ^:private on (r/atom (try (= "on" (.getItem js/localStorage storage-key))
                                   (catch :default _ false))))

;; What to show (see nes.app.meter), or nil before the first second is up
(defonce reading (r/atom nil))

(defonce ^:private counted (atom nil))

(defn on? [] @on)

(defn start-again!
  "The game stopped, or is going through time: forget what's been counted."
  []
  (reset! counted nil)
  (reset! reading nil))

(defn show! [on?]
  (start-again!)
  (reset! on on?)
  (try (.setItem js/localStorage storage-key (if on? "on" "off")) (catch :default _ nil)))

(defn note!
  "At time `ts` the display refreshed, and we ran frames that took `times`."
  [ts times]
  (when @on
    (let [now (:reading (swap! counted meter/note ts times))]
      ;; (once a second, so that's all the drawing it takes)
      (when-not (identical? now @reading) (reset! reading now)))))
