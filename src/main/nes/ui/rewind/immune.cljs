(ns nes.ui.rewind.immune
  "Choosing what doesn't rewind (nes.app.rewind.immune): while the game's paused,
  outlines round its objects, to click or tap, and a line under the screen
  that says what's been chosen."
  (:require [nes.app.current :as current]
            [nes.app.rewind.immune :as immune]
            [nes.app.screen :as screen]
            [nes.app.state :refer [db]]))

(def ^:private finger
  "How far from an object a tap can land and still count, in pixels of the page."
  16)

(defn- tap! [^js event]
  (let [^js svg (.-currentTarget event)
        ;; from the page's pixels to the NES's, wherever the picture is in its box
        ^js to-screen (.inverse (.getScreenCTM svg))
        p (.matrixTransform (js/DOMPoint. (.-clientX event) (.-clientY event)) to-screen)]
    (immune/choose-at! (current/emulator-instance) (.-x p) (.-y p) (* finger (.-a to-screen)))))

(defn- outline [{:keys [x y w h name]} chosen?]
  (let [color (if chosen? "#3fd97f" "#ffffff")]
    [:g {:class (if chosen? "immune" "choosable")}
     ;; dark behind light, to show up on any background
     [:rect {:x x :y y :width w :height h :rx 2 :vector-effect "non-scaling-stroke"
             :stroke "rgba(0,0,0,0.6)" :stroke-width 4 :fill color :fill-opacity (if chosen? 0.25 0)}]
     [:rect {:x x :y y :width w :height h :rx 2 :vector-effect "non-scaling-stroke"
             :stroke color :stroke-width 2 :fill "none" :stroke-dasharray (when-not chosen? "4 3")}]
     (when chosen?
       ;; (kept clear of the edges, so it can be read)
       [:text {:x (-> (+ x (/ w 2)) (max 24) (min 232)) :y (- y 3) :text-anchor "middle" :font-size 7 :font-family "system-ui, sans-serif"
               :fill color :stroke "rgba(0,0,0,0.75)" :stroke-width 2 :paint-order "stroke"}
        name])]))

(defn layer
  "Over the screen: the chosen objects outlined in green, and while paused
  the others too, with dashes."
  []
  @current/frame-tick
  @current/inspect-tick
  (let [paused? (= :paused (:status @db))
        chosen @immune/chosen]
    (when (or paused? (seq chosen))
      (when-let [objects (seq (filter #(or paused? (when-let [c (chosen (:slot %))] (not (:away? c))))
                                      (immune/on-screen (current/emulator-instance))))]
        [:svg {:class "immune-layer"
               :viewBox (str "0 0 " screen/width " " screen/height)
               :preserveAspectRatio "xMidYMid meet"
               :on-click (when paused? tap!)
               :style {:position "absolute" :inset 0 :width "100%" :height "100%"
                       :cursor (when paused? "pointer")
                       :pointer-events (if paused? "auto" "none")}}
         (for [o objects]
           ^{:key (:slot o)} [outline o (contains? chosen (:slot o))])]))))

(defn chooser
  "Under the screen: how to choose, and what's chosen, each with a button to
  let it go."
  []
  @current/inspect-tick
  (let [paused? (= :paused (:status @db))
        chosen @immune/chosen
        e (current/emulator-instance)]
    (when (and (immune/possible? e) (or paused? (seq chosen)))
      [:div {:class "immune-chooser"
             :style {:display "flex" :gap "4px 8px" :align-items "center" :flex-wrap "wrap" :font-size "13px"}}
       [:span {:title "As in the game Braid: these stay as they are now while everything else goes back"}
        "Won't rewind:"]
       (for [[slot {:keys [name gone?]}] (sort-by key chosen)]
         ^{:key slot}
         [:button {:title "Let it rewind again"
                   :on-click #(immune/toggle! e {:slot slot :name name})}
          name (when gone? " (gone)") " ✕"])
       (when paused?
         [:span {:style {:color "#57606a"}}
          (cond
            (seq (immune/on-screen e)) "tap things on the screen to choose them"
            (empty? chosen) "nothing here to choose. Pause when there's an enemy about")])])))
