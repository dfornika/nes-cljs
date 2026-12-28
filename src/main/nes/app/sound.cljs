(ns nes.app.sound
  "The sound on/off switch and volume, remembered between visits, and
  which of the sound chip's channels are muted, which isn't.

  Sound is on unless it's been turned off: people expect to hear a game. But
  browsers won't start audio until the user clicks or presses a key on the
  page, so `on?` is what's wanted, and it's heard from the first click or key
  press."
  (:require [nes.app.audio :as audio]
            [nes.app.current :as current]
            [nes.app.state :refer [db]]
            [nes.emulator :as emu]))

(def ^:private storage-key "nes-cljs.sound")

(defn- load-prefs []
  (try
    (some-> (.getItem js/localStorage storage-key) js/JSON.parse (js->clj :keywordize-keys true))
    (catch :default _ nil)))

(defn- save-prefs! []
  (try
    (.setItem js/localStorage storage-key
              (js/JSON.stringify (clj->js (select-keys (:sound @db) [:on? :volume]))))
    (catch :default _ nil)))

(defn volume [] (get-in @db [:sound :volume] 0.6))
(defn on? [] (get-in @db [:sound :on?] true))

(defn- start!
  "Start the audio, if the browser allows it now. It does during a click or a
  key press. (On a touch screen that's when the finger is lifted: putting it
  down might be the start of a scroll.)"
  []
  (let [^js activation (.-userActivation js/navigator)]
    (when (or (nil? activation) (.-isActive activation))
      (-> (js/Promise.resolve)
          (.then #(audio/enable! (volume)))
          (.catch (fn [e]
                    (js/console.warn "Couldn't start sound:" e)
                    (swap! db assoc-in [:sound :on?] false)))))))

(defn turn-on! []
  (swap! db assoc-in [:sound :on?] true)
  (save-prefs!)
  (start!))

(defn turn-off! []
  (audio/disable!)
  (swap! db assoc-in [:sound :on?] false)
  (save-prefs!))

(defn toggle! [] (if (on?) (turn-off!) (turn-on!)))

(defn set-volume! [v]
  (swap! db assoc-in [:sound :volume] v)
  (audio/set-volume! v)
  (save-prefs!))

;; ---------------------------------------------------------------------------
;; Muting channels

(defn muted
  "The channels left out, a set of ids (nes.emulator/sound-channel-ids)."
  []
  (get-in @db [:sound :muted] #{}))

(defn- mute! [ids]
  (swap! db assoc-in [:sound :muted] ids)
  (some-> (current/emulator-instance) (emu/mute-channels! ids)))

(defn toggle-mute! [id]
  (mute! (if (contains? (muted) id) (disj (muted) id) (conj (muted) id))))

(defn solo!
  "Mute every channel but `id`; or if that's how it is, none."
  [id]
  (let [others (disj (set emu/sound-channel-ids) id)]
    (mute! (if (= others (muted)) #{} others))))

;; ---------------------------------------------------------------------------

(defonce ^:private installed? (atom false))

(defn install!
  "Restore the saved settings, and start sound at the first click or key
  press. (And at a later one, if the browser has stopped it: phones do, for a
  call.)"
  []
  (when-not @installed?
    (reset! installed? true)
    (let [{:keys [on? volume]} (load-prefs)]
      (when (some? on?) (swap! db assoc-in [:sound :on?] on?))
      (when volume (swap! db assoc-in [:sound :volume] volume)))
    (doseq [event ["pointerdown" "pointerup" "click" "keydown"]]
      (.addEventListener js/window event #(when (and (on?) (not (audio/playing?))) (start!))))))
