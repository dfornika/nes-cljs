(ns nes.ui.sound
  "The Sound tab: what each of the sound chip's five channels is playing,
  with its waveform, and switches to leave channels out."
  (:require [clojure.string :as str]
            [nes.app.console :as console]
            [nes.app.current :as current]
            [nes.app.sound :as sound]
            [nes.app.state :refer [db]]
            [nes.emulator :as emu]
            [nes.inspect.sound :as inspect]
            [reagent.core :as r]
            [zeropage.disasm :refer [hex]]))

(def ^:private mono {:font-family "ui-monospace, Menlo, Consolas, monospace"})
(def ^:private muted-text {:color "#57606a"})

(def ^:private about
  [{:id :pulse-1 :name "Pulse 1" :color "#0969da" :top 15 :registers "$4000–$4003"
    :about "A square wave, usually the tune."}
   {:id :pulse-2 :name "Pulse 2" :color "#8250df" :top 15 :registers "$4004–$4007"
    :about "Another, usually harmony or an echo of the first."}
   {:id :triangle :name "Triangle" :color "#1a7f37" :top 15 :registers "$4008–$400B"
    :about "A softer wave, usually the bass."}
   {:id :noise :name "Noise" :color "#bf8700" :top 15 :registers "$400C–$400F"
    :about "Random bits: drums, explosions, wind."}
   {:id :dmc :name "Samples (DMC)" :color "#cf222e" :top 127 :registers "$4010–$4013"
    :about "Plays recordings from the cartridge: drums, voices. Many games don't use it."}])

(def ^:private window
  "How much of the wave to show, in samples: 20 ms."
  960)

(defn- wave-picture
  "The wave as a line, `top` being as high as it can go."
  [wave top color silent?]
  (let [y (fn [level] (- 62 (* 60 (/ level top))))
        ;; a point only where the level changes: the lines between are flat
        points (loop [i 1, prev (first wave), out [(str "M0 " (y (first wave)))]]
                 (if (< i window)
                   (let [v (nth wave i)]
                     (recur (inc i) v (if (== v prev) out (conj out (str "H" i "V" (y v))))))
                   (conj out (str "H" window))))]
    [:svg {:view-box (str "0 0 " window " 64") :preserve-aspect-ratio "none"
           :style {:width "100%" :height "64px" :display "block" :background "#f6f8fa"
                   :border "1px solid #eaeef2" :border-radius "4px"}}
     [:path {:d (str/join points) :fill "none" :stroke (if silent? "#afb8c1" color)
             :stroke-width 1.5 :vector-effect "non-scaling-stroke"}]]))

(defn- hz-label [hz]
  (if (>= hz 10000) (str (.toFixed (/ hz 1000) 1) " kHz") (str (.toFixed hz (if (< hz 1000) 1 0)) " Hz")))

(def ^:private shapes ["⅛ high" "¼ high" "½ high" "¾ high"])

(defn- headline
  "The big text: the note, or what else the channel is doing."
  [id {:keys [playing? hz short? volume]}]
  (cond
    (or (not playing?) (and volume (zero? volume))) "–"
    (= id :dmc) "sample"
    (and (= id :noise) short?) (:name (inspect/note (/ hz 93)))
    (= id :noise) "noise"
    :else (:name (inspect/note hz))))

(defn- details [id {:keys [playing? hz duty sliding? fading? short? level address size to-go volume]}]
  (let [silent? (or (not playing?) (and volume (zero? volume)))]
    (str/join
     " · "
     (remove nil?
             (case id
               (:pulse-1 :pulse-2)
               (if silent?
                 ["silent"]
                 [(hz-label hz)
                  (let [c (:cents (inspect/note hz))] (when-not (zero? c) (str (when (pos? c) "+") c " cents")))
                  (shapes duty) (when fading? "fading") (when sliding? "sliding")])
               :triangle (if silent? ["silent"] [(hz-label hz)])
               :noise (if silent?
                        ["silent"]
                        [(str (hz-label hz) " of random bits") (when short? "short pattern") (when fading? "fading")])
               :dmc (if playing?
                      [(str "from " (hex address 4)) (str (- size to-go) " of " size " bytes") (str (hz-label hz) " of bits")]
                      ["no sample" (str "level " level)]))))))

(defn- volume-bar [volume color]
  [:div {:title (str "Volume " volume " of 15")
         :style {:display "flex" :align-items "center" :gap "6px" :font-size "12px"}}
   [:div {:style {:flex 1 :height "8px" :background "#eaeef2" :border-radius "4px" :overflow "hidden"}}
    [:div {:style {:width (str (* 100 (/ volume 15)) "%") :height "100%" :background color}}]]
   [:span {:style (merge mono {:width "2ch" :text-align "right"})} volume]])

(defn- channel-card [e {:keys [id name color top registers about]} info muted]
  (let [muted? (contains? muted id)
        solo? (= muted (disj (set emu/sound-channel-ids) id))
        {:keys [playing? volume]} info]
    [:div {:data-channel (cljs.core/name id)
           :style {:border "1px solid #d0d7de" :border-left (str "4px solid " (if muted? "#d0d7de" color))
                   :border-radius "6px" :padding "10px 12px" :min-width "260px" :flex "1 1 300px"
                   :max-width "560px" :box-sizing "border-box"}}
     [:div {:style {:display "flex" :align-items "center" :gap "8px" :flex-wrap "wrap"}}
      [:strong {:style {:flex 1 :white-space "nowrap"} :title about} name]
      [:button {:on-click #(sound/toggle-mute! id) :aria-pressed muted?
                :title "Leave this channel out. The game can't tell."}
       (if muted? "Unmute" "Mute")]
      [:button {:on-click #(sound/solo! id) :aria-pressed solo?
                :title "Leave out all the others"}
       (if solo? "Hear all" "Only this")]]
     [:div {:style (merge mono {:font-size "26px" :line-height "36px" :color (if muted? "#8c959f" color)})}
      (headline id info)]
     [:div {:style (merge muted-text mono {:font-size "12px" :min-height "32px"})} (details id info)]
     [wave-picture (inspect/steady-window (emu/sound-wave e id) window) top color muted?]
     [:div {:style {:margin-top "6px" :min-height "18px"}}
      (if volume
        [volume-bar (if playing? volume 0) (if muted? "#afb8c1" color)]
        [:span {:style (merge muted-text {:font-size "12px"})}
         (if (= id :dmc) "Its level is its volume: 0–127" "No volume control")])]
     [:div {:style (merge muted-text {:font-size "12px" :margin-top "6px"})}
      about " " [:span {:style mono} registers]]]))

(defn- needs-our-console []
  [:div
   [:p {:style {:margin-top 0}}
    "This tab looks inside NES.cljs's own sound chip, and the game is running on jsnes, which has another."]
   [:button {:on-click #(console/run-on! :nes-cljs) :disabled (:needs-jsnes? @db)} "Run it on NES.cljs's own console"]
   [:p {:style (merge muted-text {:font-size "13px"})}
    (if (:needs-jsnes? @db)
      "But our console can't: it doesn't have this type of cartridge yet."
      "The game starts again from power on. You can switch back in the CPU tab.")]])

(defn sound-view []
  (r/with-let [_ nil]
    @current/inspect-tick
    (if-let [e (current/emulator-instance)]
      (if-let [channels (emu/sound-channels e)]
        (let [muted (sound/muted)]
          ;; each game loaded is a new emulator, so ask every time
          (emu/record-waves! e true)
          [:div
           [:p {:style (merge muted-text {:margin-top 0 :font-size "14px"})}
            "The sound chip has five channels, each making one sound at a time. "
            "The pictures show the last 20 milliseconds or so of each."
            (when-not (sound/on?) " Sound is off: turn it on under the screen to hear them.")
            (when (= :paused (:status @db)) " Paused: this is the sound at this moment.")]
           [:div {:style {:display "flex" :gap "12px" :flex-wrap "wrap"}}
            (for [{:keys [id] :as channel} about]
              ^{:key id} [channel-card e channel (channels id) muted])]])
        [needs-our-console])
      [:p {:style muted-text} "Load a ROM to see what its sound chip is playing."])
    (finally
      (some-> (current/emulator-instance) (emu/record-waves! false)))))
