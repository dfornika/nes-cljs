(ns nes.ui.rewind.immune
  "Choosing what doesn't rewind (nes.app.rewind.immune): outlines round the
  game's objects, to click or tap while it's running or paused, and under the
  screen, the menu that says what rewinds."
  (:require [nes.app.current :as current]
            [nes.app.rewind.immune :as immune]
            [nes.app.screen :as screen]
            [nes.app.state :refer [db]]))

(defn- reach
  "How far from an object this can land and still count, in pixels of the
  page. Fingers are wide, and the objects may be on the move."
  [^js event]
  (if (= "mouse" (.-pointerType event)) 12 24))

(defn- tap! [^js event]
  (let [^js svg (.-currentTarget event)
        ;; from the page's pixels to the NES's, wherever the picture is in its box
        ^js to-screen (.inverse (.getScreenCTM svg))
        p (.matrixTransform (js/DOMPoint. (.-clientX event) (.-clientY event)) to-screen)]
    (immune/choose-at! (current/emulator-instance) (.-x p) (.-y p) (* (reach event) (.-a to-screen)))))

(defn- outline [{:keys [x y w h name]} chosen? named?]
  (let [color (if chosen? "#3fd97f" "#ffffff")]
    [:g {:class (if chosen? "immune" "choosable")}
     ;; dark behind light, to show up on any background
     [:rect {:x x :y y :width w :height h :rx 2 :vector-effect "non-scaling-stroke"
             :stroke "rgba(0,0,0,0.6)" :stroke-width 4 :fill color :fill-opacity (if chosen? 0.25 0)}]
     [:rect {:x x :y y :width w :height h :rx 2 :vector-effect "non-scaling-stroke"
             :stroke color :stroke-width 2 :fill "none" :stroke-dasharray (when-not chosen? "4 3")}]
     (when named?
       ;; (kept clear of the edges, so it can be read)
       [:text {:x (-> (+ x (/ w 2)) (max 24) (min 232)) :y (- y 3) :text-anchor "middle" :font-size 7 :font-family "system-ui, sans-serif"
               :fill color :stroke "rgba(0,0,0,0.75)" :stroke-width 2 :paint-order "stroke"}
        name])]))

(defn layer
  "Over the screen, while things can be tapped: what's immune outlined in
  green, and what isn't with dashes. The ones tapped are named."
  []
  @current/frame-tick
  @current/inspect-tick
  (let [everything? @immune/everything?
        picked @(immune/picked)
        e (current/emulator-instance)]
    (when (and @immune/choosing? (immune/possible? e))
      [:svg {:class "immune-layer"
             :viewBox (str "0 0 " screen/width " " screen/height)
             :preserveAspectRatio "xMidYMid meet"
             ;; Not on-click: that comes when the finger's lifted, when a
             ;; Goomba has walked on, and on a phone not at all if another
             ;; finger is on the controller
             :on-pointer-down tap!
             :style {:position "absolute" :inset 0 :width "100%" :height "100%"
                     :touch-action "manipulation" :user-select "none" :-webkit-user-select "none"
                     :cursor "pointer"}}
       (for [{:keys [slot] :as o} (immune/on-screen e)
             :let [p (picked slot)
                   picked? (boolean (and p (not (:away? p))))]]
         ^{:key slot} [outline o (not= everything? picked?) picked?])])))

(defn chooser
  "Under the screen: a menu of what rewinds."
  []
  @current/inspect-tick
  (let [e (current/emulator-instance)]
    (when (immune/possible? e)
      [:div
       [:label {:title "Enemies, lifts and power-ups can stay as they are when you go back in time, as in the game Braid: all of them, or the ones you tap, while you play or not."}
        "Rewind "
        [:select {:value (name (immune/mode))
                  :on-change (fn [^js event]
                               (immune/use-mode! e (keyword (.. event -target -value)))
                               ;; so the arrow keys go to the game
                               (.. event -target blur))}
         (for [[id words] immune/modes]
           ^{:key id} [:option {:value (name id)} words])]]])))
