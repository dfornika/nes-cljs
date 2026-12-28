(ns nes.ui.performance
  "How the emulator is doing, over a corner of the screen."
  (:require [nes.app.performance :as performance]
            [nes.app.state :refer [db]]))

(defn- fixed [n places] (if n (.toFixed n places) "–"))

(defn readout []
  (let [{:keys [status machine]} @db]
    (when (and (performance/on?) (contains? #{:running :paused :crashed} status))
      (let [{:keys [fps frame-ms worst-ms load display-hz]} (when (= status :running) @performance/reading)]
        [:table {:class "screen-label performance"}
         [:tbody
          (for [[label value] [["fps" (fixed fps 0)]
                               ["frame" (str (fixed frame-ms 1) " ms")]
                               ["worst" (str (fixed worst-ms 1) " ms")]
                               ["load" (str (fixed (some-> load (* 100)) 0) "%")]
                               ["display" (str (fixed display-hz 0) " Hz")]
                               ["core" (if (= machine :jsnes) "jsnes" "NES.cljs")]]]
            ^{:key label} [:tr [:th label] [:td value]])]]))))

(defn switch
  "The checkbox for it, beside those for the overlays."
  []
  [:label {:class "performance-switch"
           :title "Frames a second; how long each takes to work out (on average, and the longest in the last second); how much of the time that is, 100% being as fast as this device can go; how often your display refreshes; and which emulator is running"
           :style {:cursor "pointer"}}
   [:input {:type "checkbox" :checked (performance/on?)
            :on-change #(performance/show! (not (performance/on?)))}]
   " Performance"])
