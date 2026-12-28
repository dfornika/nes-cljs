(ns nes.ui.rewind.immune
  "Choosing what doesn't rewind (nes.app.rewind.immune): outlines round the
  game's objects, to click or tap while it's running or paused, and under the
  screen, the switches for that, and what's been chosen."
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
  "Over the screen: the immune objects outlined in green, and while choosing
  the others too, with dashes. When everything's immune they're only outlined
  while choosing, and only the exceptions are named."
  []
  @current/frame-tick
  @current/inspect-tick
  (let [choosing? @immune/choosing?
        everything? @immune/everything?
        picked @(immune/picked)
        e (current/emulator-instance)]
    (when (and (immune/shown?) (immune/possible? e))
      [:svg {:class "immune-layer"
             :viewBox (str "0 0 " screen/width " " screen/height)
             :preserveAspectRatio "xMidYMid meet"
             ;; Not on-click: that comes when the finger's lifted, when a
             ;; Goomba has walked on, and on a phone not at all if another
             ;; finger is on the controller
             :on-pointer-down (when choosing? tap!)
             :style {:position "absolute" :inset 0 :width "100%" :height "100%"
                     :touch-action "manipulation" :user-select "none" :-webkit-user-select "none"
                     :cursor (when choosing? "pointer")
                     :pointer-events (if choosing? "auto" "none")}}
       (for [{:keys [slot] :as o} (immune/on-screen e)
             :let [p (picked slot)
                   picked? (boolean (and p (not (:away? p))))]
             :when (or choosing? picked?)]
         ^{:key slot} [outline o (not= everything? picked?) picked?])])))

(defn chooser
  "Under the screen: the switches for making everything immune and for
  choosing, and what's chosen, each with a button to undo it."
  []
  @current/inspect-tick
  (let [choosing? @immune/choosing?
        everything? @immune/everything?
        e (current/emulator-instance)]
    (when (immune/possible? e)
      [:div {:class "immune-chooser"}
       [:label {:title "You go back in time, and so does the level, but enemies, lifts and power-ups stay as they are."}
        [:input {:type "checkbox" :checked everything?
                 :on-change #(immune/toggle-everything! e)}]
        " Only rewind me"]
       [:label {:title (if everything?
                         "Outlines enemies, lifts and power-ups. Tap one, while you play or not, and it rewinds with you. Tap it again to undo that."
                         "Outlines enemies, lifts and power-ups. Tap one, while you play or not, and it stays as it is when everything else rewinds, as in the game Braid. Tap it again to let it go.")}
        [:input {:type "checkbox" :checked choosing?
                 :on-change #(swap! immune/choosing? not)}]
        (if everything? " And what I tap" " Don't rewind what I tap")]
       (for [[slot {:keys [name gone?]}] (sort-by key @(immune/picked))
             :let [words (str name (when gone? " (gone)"))]]
         ^{:key slot}
         [:button {:title (str words (if everything? ": don't rewind it" ": let it rewind again"))
                   :on-click #(immune/toggle! e {:slot slot :name name})}
          [:span words] " ✕"])])))
