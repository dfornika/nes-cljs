(ns nes.ui.app
  "The top level of the site."
  (:require [reagent.core :as r]
            [nes.ui.components :as c]
            [nes.app.console :as console]
            [nes.app.current :as current]
            [nes.app.loading :as loading]
            [nes.app.rewind :as rewind]
            [nes.rom :as rom]
            [nes.app.screen :as screen]
            [nes.ui.background :refer [background-view]]
            [nes.ui.breakpoints :refer [break-notice]]
            [nes.ui.code-log :refer [code-log-view]]
            [nes.ui.cpu :refer [cpu-view]]
            [nes.ui.instructions :refer [instructions-view]]
            [nes.ui.drawer :refer [drawer]]
            [nes.ui.overlay :as overlay-view]
            [nes.ui.rewind.immune :as immune-view]
            [nes.ui.splitter :as splitter :refer [splitter]]
            [nes.app.input :as input]
            [nes.app.sound :as sound]
            [nes.ui.lens :refer [lens-view]]
            [nes.ui.logo :refer [logo]]
            [nes.ui.palette :refer [palette-view]]
            [nes.ui.ppu :refer [ppu-view]]
            [nes.ui.schematic :refer [schematic-view]]
            [nes.ui.sound :refer [sound-view]]
            [nes.ui.sprites :refer [sprites-view]]
            [nes.ui.memory :refer [memory-view]]
            [nes.app.state :refer [db dev-tools]]
            [nes.ui.tiles :refer [tiles-view]]
            [nes.ui.touchpad :as touchpad]
            [nes.ui.boundary :as ui]))

(def sample-roms
  [{:name "Star Run"
    :url "roms/cartridj/star-run.nes"
    :names "roms/cartridj/star-run.debug.edn"
    :about "https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/star-run/src/cljc/star_run/core.cljc"
    :blurb "Star Tower's hopper on a level six screens wide: the background scrolls. Run right for the stars; mind the spikes and the pits. Start to play, A to jump, Up and Down on ladders."
    :credit "written in ClojureScript with cartridj"}
   {:name "Star Tower"
    :url "roms/cartridj/tower.nes"
    :names "roms/cartridj/tower.debug.edn"
    :about "https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/tower/src/cljc/tower/core.cljc"
    :blurb "Star Hopper climbs: ladders, planks to jump up through, spikes that fall, and a tune. Start to play, Left and Right to run, A to jump (hold for higher), Up and Down on ladders."
    :credit "written in ClojureScript with cartridj"}
   {:name "Alienscape"
    :url "roms/cartridj/alienscape.nes"
    :names "roms/cartridj/alienscape.debug.edn"
    :about "https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/alienscape/src/cljc/alienscape/core.cljc"
    :blurb "Star Hopper's rules in a room from Hexany's Alienscape: collect the orbs, mind the biters. Start to play, Left and Right to run, A to jump (high)."
    :credit "art by Hexany Ives (CC0); written in ClojureScript with cartridj"}
   {:name "Star Hopper"
    :url "roms/cartridj/hopper.nes"
    :names "roms/cartridj/hopper.debug.edn"
    :about "https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/hopper/src/cljc/hopper/core.cljc"
    :blurb "A platform game on one screen: run and jump round the girders for the stars, and keep clear of the spikes. Start to play, Left and Right to run, A to jump."
    :credit "written in ClojureScript with cartridj"}
   {:name "Catch the Stars"
    :url "roms/cartridj/catch.nes"
    :names "roms/cartridj/catch.debug.edn"
    :about "https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/catch/src/cljc/catch/core.cljc"
    :blurb "A small game: catch stars, dodge the spiky thing, which speeds up as you score. Start to play, D-pad to move."
    :credit "written in ClojureScript with cartridj"}
   {:name "Hello"
    :url "roms/cartridj/hello.nes"
    :names "roms/cartridj/hello.debug.edn"
    :about "https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/hello/src/cljc/hello/core.cljc"
    :blurb "A face you can move with the D-pad; A changes the background. The smallest program that feels like a game."
    :credit "written in ClojureScript with cartridj"}
   {:name "Concentration Room"
    :url "roms/croom/croom.nes"
    :about "roms/croom/README.html"
    :blurb "A card-matching game. Flip two cards; keep them if they match."
    :credit "by Damian Yerrick · GPL v3"}
   {:name "Thwaite"
    :url "roms/thwaite/thwaite.nes"
    :about "https://github.com/pinobatch/thwaite-nes/tree/v0.04"
    :blurb "Defend the town from missiles. Explosions flicker, which may bother people sensitive to flashing light."
    :credit "by Damian Yerrick · GPL v3"}
   {:name "240p Test Suite"
    :url "roms/240p/240pee.nes"
    :about "https://github.com/pinobatch/240p-test-mini/tree/v0.23/nes"
    :blurb "Test patterns: grids, color bars, scrolling, sprites, sound. Good for poking at with the inspectors."
    :credit "by Damian Yerrick, after Artemio Urbina · GPL v2+"}])

(def ^:private ladder-rungs
  "The ladder's rungs, bottom first (their source: games/ladder in the
  toolkit's repo)."
  [{:id "nil"    :about "A valid cartridge that does nothing: one instruction, jumping to itself."}
   {:id "color"  :about "One change to the picture: wait for the PPU, set the backdrop color, stop."}
   {:id "pulse"  :about "The smallest game loop: a main loop and an NMI handler, in step. The color changes every 16 frames."}
   {:id "pad"    :about "Input: Left and Right on the D-pad step through colors."}
   {:id "sprite" :about "Something to move: a ball you steer with the D-pad."}])

(defn- file-button
  "A button that opens the file chooser, through a hidden file input."
  []
  (let [input (atom nil)]
    (fn []
      [:<>
       [:button {:on-click #(some-> ^js @input (.click))
                 :title "A .nes file (or a .zip with one inside). If the game has a names file (.debug.edn), choose both, and the Lens and CPU tabs can use its names."}
        "Open ROM…"]
       [:input {:type "file"
                :multiple true
                :accept ".nes,.zip,.gz,.edn"
                :ref #(reset! input %)
                :style {:display "none"}
                :on-change (fn [^js e]
                             (loading/load-files! (array-seq (js/Array.from (.. e -target -files))))
                             ;; so choosing the same file again still fires
                             (set! (.. e -target -value) ""))}]])))

(defn- hold-button
  "A button that goes through time for as long as it's held."
  [way label title enabled?]
  (let [press (fn [down?] (fn [_] (rewind/press! :button way down?)))]
    [:button {:title title
              :disabled (not enabled?)
              :on-pointer-down (press true)
              :on-pointer-up (press false)
              :on-pointer-leave (press false)
              :on-pointer-cancel (press false)
              ;; a long press on a phone would open a menu, or scroll
              :on-context-menu #(.preventDefault %)
              :style {:touch-action "none" :user-select "none" :-webkit-user-select "none"}}
     label]))

(defn- time-notice
  "While going through time: how fast, and how far back."
  []
  (when-let [{:keys [speed frames-back]} @rewind/status]
    [:div {:class "time-notice"}
     (if (neg? speed) "◀◀ " "▶▶ ")
     (.toFixed (abs speed) (if (< (abs speed) 1) 2 1)) "×"
     (when frames-back
       (str " · " (.toFixed (/ frames-back 60.0988) 1) " s back"))]))

(defn- controls []
  (let [{:keys [status]} @db
        paused? (= status :paused)
        loaded? (contains? #{:running :paused :crashed} status)]
    [:div {:class "control-row"}
     ;; (the touch controller has these two as well, so they're hidden beside it)
     [:span {:class "control-group time-buttons"}
      [hold-button :back "◀◀ Rewind"
       "Hold to go back, up to a minute; longer is faster. If you go too far, ▶▶ comes forward again. Let go of both to play on from there (or while paused, to stay there). Also the R key, or L2 on a gamepad: how far you press it sets the speed."
       (rewind/available? (current/emulator-instance))]
      [hold-button :forward "▶▶"
       "Hold to fast-forward. While rewinding or paused, goes forward again through what you've rewound. Also the F key, or R2 on a gamepad."
       loaded?]]
     (if (= status :running)
       [:button {:on-click console/pause!} "Pause"]
       [:button {:on-click console/resume! :disabled (not paused?)} "Run"])
     [:button {:on-click console/reset-console! :disabled (not loaded?)} "Reset"]
     [:span {:class (str "control-group step-buttons" (when-not paused? " idle"))}
      "Step"
      [:button {:on-click console/step-instruction!
                :disabled (not paused?)
                :title "Run one CPU instruction, then pause"}
       "instruction"]
      [:button {:on-click console/step-scanline!
                :disabled (not paused?)
                :title "Run until the PPU starts the next line of the picture, then pause"}
       "line"]
      [:button {:on-click console/step-frame!
                :disabled (not paused?)
                :title "Run to the end of this frame (up to 1/60th of a second), then pause"}
       "frame"]]]))

(defn- why-no-rewind
  "Why the Rewind button is greyed out. (Written on the page: on a phone
  there's no pointing at a button to read its title.)"
  []
  (let [{:keys [status needs-jsnes?]} @db
        mapper (get-in @db [:rom :header :mapper])]
    (when (and (contains? #{:running :paused :crashed} status)
               (not (rewind/available? (current/emulator-instance))))
      [:div {:class "no-rewind"}
       (if needs-jsnes?
         (str "No rewind for this game: its cartridge is a type NES.cljs's own console doesn't have yet ("
              (rom/mapper-names mapper (str "mapper " mapper)) "), so it's running on jsnes.")
         [:<> "No rewind on jsnes. "
          [:button {:on-click #(console/run-on! :nes-cljs)
                    :title "Starts the game again, from power on"}
           "Run it on NES.cljs's own console"]])])))

(defn- sound-and-speed []
  (let [on? (sound/on?)
        speed (console/speed)]
    [:div {:class "control-row"}
     [:span {:class "control-group"}
      [:button {:on-click sound/toggle! :title (if on? "Turn sound off" "Turn sound on")
                :style {:min-width "106px"}}
       (if on? "🔊 Sound on" "🔇 Sound off")]
      [:input {:type "range" :class "volume" :min 0 :max 1 :step 0.05 :value (sound/volume)
               :disabled (not on?) :title "Volume" :style {:width "90px"}
               :on-change #(sound/set-volume! (js/parseFloat (.. % -target -value)))}]]
     [:label {:title "Slow motion or fast-forward. Sound is muted at speeds other than 1×."}
      "Speed "
      [:select {:value (str speed)
                :on-change #(console/set-speed! (js/parseFloat (.. % -target -value)))}
       (for [s console/speeds] ^{:key s} [:option {:value (str s)} (str s "×")])]]
     (when (and on? (not= speed 1))
       [:small {:style {:color "#57606a"}} "(muted while not at 1×)"])]))

(defn- screen-area
  "The screen, which you can also drop a .nes file onto (and its names file)."
  []
  (let [dragging? (r/atom false)]
    (fn []
      (let [{:keys [status]} @db]
        [:div {:class "screen-box"
               :style {:outline (when @dragging? "3px dashed #54aeff")}
               :on-drag-over (fn [^js e] (.preventDefault e) (reset! dragging? true))
               :on-drag-leave #(reset! dragging? false)
               :on-drop (fn [^js e]
                          (.preventDefault e)
                          (reset! dragging? false)
                          (loading/load-files! (array-seq (js/Array.from (.. e -dataTransfer -files)))))}
         [screen/canvas {:fill? true}]
         [overlay-view/layer]
         [immune-view/layer]
         [time-notice]
         (when (contains? #{nil :empty} status)
           [:div {:style {:position "absolute" :inset 0
                          :display "flex" :align-items "center" :justify-content "center"
                          :color "#8c959f" :text-align "center" :padding "24px"}}
            "Open a .nes ROM file (or a .zip with one inside), drop one here, or pick one from Samples above."])
         (when (= status :paused)
           [:div {:style {:position "absolute" :top "8px" :right "8px"
                          :background "rgba(0,0,0,0.6)" :color "white"
                          :padding "2px 8px" :border-radius "4px" :font-size "12px"}}
            "EMULATOR PAUSED"])]))))

(defn- kb [s]
  [:kbd {:style {:font-family "ui-monospace, Menlo, Consolas, monospace"
                 :border "1px solid #d0d7de" :border-bottom-width "2px"
                 :border-radius "4px" :padding "0 5px" :background "#f6f8fa"}}
   s])

(defn- key-legend []
  (let [pads (:gamepads @db)]
    [:div
     [:h3 {:style {:margin-top 0}} "Controls"]
     [:label {:style {:display "block" :margin-bottom "8px" :cursor "pointer"}}
      [:input {:type "checkbox" :checked (boolean (touchpad/shown?))
               :on-change #(touchpad/show! (not (touchpad/shown?)))}]
      " Show the touch controller (on by default on touch screens)"]
     [:table {:style {:border-spacing "0 3px"}}
      [:thead
       [:tr {:style {:color "#57606a" :font-size "13px" :text-align "left"}}
        [:th] [:th {:style {:font-weight "normal"}} "Player 1"]
        [:th {:style {:font-weight "normal" :padding-left "16px"}} "Player 2"]]]
      [:tbody
       (for [[button p1 p2] input/key-legend]
         ^{:key button}
         [:tr [:td {:style {:padding-right "12px"}} button]
          [:td [kb p1]]
          [:td {:style {:padding-left "16px"}} [kb p2]]])]]
     [:div {:style {:margin-top "10px" :font-size "13px"}}
      [:strong "Gamepads: "]
      (if (empty? pads)
        [:span {:style {:color "#57606a"}}
         "none found. Connect one and press a button on it (browsers only reveal gamepads after a button press)."]
        [:span (interpose ", " (for [[i {:keys [id]}] (map-indexed vector pads)]
                                 ^{:key i} [:span "player " (inc i) ": " [:span {:style {:color "#57606a"}} id]]))])
      [:div {:style {:color "#57606a" :margin-top "4px"}}
       "Face buttons: right/top = A, bottom/left = B, like the NES pad. D-pad or left stick to move. "
       "L2 rewinds, and R2 comes forward again if you go too far; let go of both to play on. Otherwise R2 fast-forwards. The further you press, the faster."]]]))

(defn- hex [n width]
  (str "$" (.padStart (.toUpperCase (.toString n 16)) width "0")))

(defn- kib [n] (str (/ n 1024) " KB"))

(defn- bits-label
  "A size in bytes the way 1991 game magazines wrote memory sizes: in
  kilobits (K) or megabits (M). 32 KB = 256 K."
  [bytes]
  (let [kbit (/ (* bytes 8) 1024)]
    (if (>= kbit 1024) (str (/ kbit 1024) "M") (str kbit "K"))))

(defn- data-box
  "The cartridge summarized like Nintendo Power's 'Power Data Box'."
  [{:keys [prg-size chr-size chr-ram? mapper battery?]}]
  (let [cell {:padding "4px 10px" :text-align "center"}
        pink "#f8c8d8"]
    [:div {:style {:display "flex" :gap "14px" :align-items "flex-start" :margin-top "14px"}}
     [:div {:style {:border "2px solid #24292f" :min-width "170px"
                    :font-family "system-ui, sans-serif" :background pink}}
      [:div {:style {:background "#24292f" :color "white" :font-size "10px"
                     :letter-spacing "1px" :padding "2px 6px"}}
       "GAME PAK DATA BOX"]
      [:div {:style (merge cell {:font-size "22px" :border-bottom "2px solid #24292f"})}
       (bits-label prg-size) " × " (if chr-ram? "RAM" (bits-label chr-size))]
      [:div {:style {:display "flex" :font-size "18px"}}
       [:div {:style (merge cell {:flex 1 :border-right "2px solid #24292f"})}
        (or (rom/mapper-names mapper) (str "#" mapper))]
       [:div {:style (merge cell {:flex 1})} (if battery? "64K" "—")]]]
     [:small {:style {:color "#57606a" :max-width "300px"}}
      "In the style of the \"Power Data Box\" from Nintendo Power #20 (Jan 1991): "
      "program memory × character memory, then the mapper and the cartridge's "
      "work RAM. Sizes are in kilobits (K) or megabits (M), as chip makers counted them."]]))

(defn- rom-info
  "What the cartridge's iNES header says about it."
  []
  (if-let [{:keys [name size header sha1 patched archive archive-roms archive-entry]} (:rom @db)]
    (let [{:keys [prg-banks prg-size chr-banks chr-size chr-ram?
                  mapper mirroring battery?]} header
          row (fn [label value note]
                [:tr
                 [:th {:style {:text-align "left" :padding-right "12px" :vertical-align "top"}} label]
                 [:td value (when note [:div [:small {:style {:color "#57606a"}} note]])]])]
      [:div
       [:div [:code name] " " [:small {:style {:color "#57606a"}} "(" size " bytes"
                               (when archive [:span ", from " [:code archive]]) ")"]]
       (when (> (count archive-roms) 1)
         [:div {:style {:margin-top "6px" :font-size "13px"}}
          "Other ROMs in " [:code archive] ": "
          [:select {:value archive-entry
                    :on-change #(loading/load-from-archive! (.. % -target -value))}
           (for [r archive-roms] ^{:key r} [:option {:value r} r])]])
       (when patched
         [:div {:style {:margin-top "6px" :font-size "13px" :background "#fbefff"
                        :border "1px solid #d8b9ff" :border-radius "6px" :padding "4px 10px"}}
          "You've changed " patched (if (= 1 patched) " byte" " bytes")
          " of the ROM (from the Lens tab, the Tiles tab or the REPL), in the running game. The changes last until you load another ROM. "
          [:a {:href "#" :on-click (fn [e] (.preventDefault e) (console/download-rom!))}
           "Download the changed ROM"]])
       [:table {:style {:margin-top "8px" :border-spacing "0 6px"}}
        [:tbody
         [row "PRG ROM" (str (kib prg-size) " (" prg-banks " × 16 KB)")
          "Program code and data, read by the CPU"]
         [row "CHR" (if chr-ram?
                      "8 KB of CHR RAM"
                      (str (kib chr-size) " (" chr-banks " × 8 KB)"))
          (if chr-ram?
            "No tile graphics on the cartridge: the game writes its own into RAM"
            "Tile graphics, read by the PPU")]
         [row "Mapper" (str mapper (when-let [n (rom/mapper-names mapper)] (str " (" n ")")))
          "Hardware on the cartridge for swapping banks of ROM in and out"]
         [row "Mirroring" (cljs.core/name mirroring)
          "How the PPU's background screens are arranged"]
         (when battery? [row "Battery" "yes" "Has battery-backed save RAM"])
         [row "SHA-1" [:code {:style {:font-size "12px" :word-break "break-all"}} sha1]
          "Identifies this game whatever the file is called (the ROM without its header, as ROM databases list it). Lenses are matched by it."]]]
       [data-box header]])
    [:p {:style {:color "#57606a" :margin 0}} "No cartridge inserted."]))

(defn- popover
  "A panel that pops up over the page when a button with
  `:popover-target id` is clicked, and goes away on a click outside it
  or Escape (the browser's Popover API does that part)."
  [id & children]
  (into [:div {:id id :popover "auto" :class "popover"}] children))

(defn- hide-popover! [id]
  (some-> (js/document.getElementById id) (.hidePopover)))

(defn- samples []
  [:div {:style {:max-width "420px"}}
   [:h3 {:style {:margin-top 0}} "Sample ROMs"]
   [:p {:style {:color "#57606a" :font-size "13px"}}
    "Homebrew games and programs, free to share."]
   (for [{:keys [name url names about blurb credit]} sample-roms]
     ^{:key name}
     [:div {:style {:margin-bottom "12px"}}
      [:button {:on-click (fn []
                            (hide-popover! "samples-menu")
                            (loading/load-url! url names))
                :style {:font-weight "bold"}}
       name]
      [:div {:style {:font-size "13px" :margin-top "3px"}} blurb]
      [:small {:style {:color "#57606a"}}
       credit " · " [:a {:href about :target "_blank"} "about & source"]]])
   ;; the ladder: tiny programs, each a rung above the last
   [:div {:style {:border-top "1px solid #d0d7de" :padding-top "10px"}}
    [:div {:style {:font-weight "bold" :margin-bottom "2px"}} "The ladder"]
    [:div {:style {:font-size "13px" :margin-bottom "6px"}}
     "From a cartridge that does nothing, up to something you can steer: each adds one idea. "
     "Small enough to step through in the CPU tab. "
     [:a {:href "https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/ladder/src/cljc/ladder/core.cljc" :target "_blank"} "source"]]
    [:div {:style {:display "flex" :gap "6px" :flex-wrap "wrap"}}
     (for [{:keys [id about]} ladder-rungs]
       ^{:key id}
       [:button {:title about
                 :on-click (fn []
                             (hide-popover! "samples-menu")
                             (loading/load-url! (str "roms/cartridj/ladder-" id ".nes")
                                                (str "roms/cartridj/ladder-" id ".debug.edn")))}
        id])]]])

(def ^:private tabs
  [{:id :schematic :label "Schematic" :view schematic-view}
   {:id :cartridge :label "Cartridge" :view rom-info}
   {:id :cpu :label "CPU" :view cpu-view}
   {:id :ppu :label "PPU" :view ppu-view}
   {:id :sound :label "Sound" :view sound-view}
   {:id :code :label "Code" :view code-log-view}
   {:id :instructions :label "Instructions" :view instructions-view}
   {:id :memory :label "Memory" :view memory-view}
   {:id :lens :label "Lens" :view lens-view}
   {:id :tiles :label "Tiles (CHR)" :view tiles-view}
   {:id :sprites :label "Sprites (OAM)" :view sprites-view}
   {:id :background :label "Background" :view background-view}
   {:id :palettes :label "Palettes" :view palette-view}])

(defn- inspector
  "The tabbed panel of views into the console's insides."
  []
  (let [current (or (:inspector-tab @db) :schematic)
        {:keys [view]} (some #(when (= current (:id %)) %) tabs)]
    [:div {:class "inspector"}
     [:div {:style {:display "flex" :flex-wrap "wrap" :border-bottom "1px solid #d0d7de" :flex "none"}}
      (for [{:keys [id label]} tabs]
        ^{:key id}
        [:button {:on-click #(swap! db assoc :inspector-tab id)
                  :style {:border "none" :background "none" :cursor "pointer"
                          :padding "10px 16px" :font-size "14px"
                          :font-weight (when (= id current) "bold")
                          :border-bottom (if (= id current)
                                           "2px solid #fd8c73"
                                           "2px solid transparent")}}
         label])]
     [:div {:class "inspector-body"}
      [ui/error-boundary [view]]]]))

(defn- fullscreen? [] (some? (.-fullscreenElement js/document)))

(defn- toggle-fullscreen! []
  (if (fullscreen?)
    (.exitFullscreen js/document)
    (when-let [el (js/document.querySelector ".app")]
      (swap! db #(assoc % :theater? true :theater-before? (boolean (:theater? %))))
      (.requestFullscreen el))))

(defonce ^:private fullscreen-listener
  ;; Keep :fullscreen? in step with the browser (Escape also exits), and
  ;; afterwards go back to the big screen or not, whichever it was.
  ;; (true, so defonce sees a value and doesn't add it again on reload)
  (do (.addEventListener js/document "fullscreenchange"
                         (fn []
                           (swap! db (fn [{:keys [theater-before?] :as d}]
                                       (cond-> (assoc d :fullscreen? (fullscreen?))
                                         (and (not (fullscreen?)) (some? theater-before?))
                                         (-> (assoc :theater? theater-before?) (dissoc :theater-before?)))))))
      true))

(def ^:private corners
  "The usual sign for full screen: four corners."
  [:svg {:view-box "0 0 16 16" :width 14 :height 14 :aria-hidden true
         :fill "none" :stroke "currentColor" :stroke-width 2}
   [:path {:d "M1 5V1H5 M11 1H15V5 M15 11V15H11 M5 15H1V11"}]])

(defn- header
  "The name of the site, and buttons. On a phone it's all one line: some of
  the words (class wide) are left out."
  []
  (let [{:keys [theater? fullscreen? rom]} @db
        ;; (iPhones can't fill the whole display, except with a video)
        can-fill? (.-fullscreenEnabled js/document)]
    [:header {:class "app-header"}
     [logo {:height (if theater? 40 52)}]
     [file-button]
     [:button {:popover-target "samples-menu"} "Samples ▾"]
     [popover "samples-menu" [samples]]
     (when rom
       [:span {:class "rom-name" :title (:name rom)} [:code (:name rom)]])
     [:span {:style {:flex 1}}]
     [:button {:popover-target "controls-help" :title "Keyboard keys and gamepads" :aria-label "Controls"}
      "🎮" [:span {:class "wide"} " Controls"]]
     [popover "controls-help" [key-legend]]
     [:button {:on-click #(swap! db update :theater? not)
               :disabled fullscreen?
               ;; on a phone, one of the two is enough
               :class (when (and can-fill? (or fullscreen? (not theater?))) "wide")
               :title "Make the TV as big as the window. The inspectors pull up from the bottom."}
      (if theater? "Exit big screen" "Big screen")]
     (when can-fill?
       [:button {:on-click toggle-fullscreen!
                 :aria-label (if fullscreen? "Exit full screen" "Full screen")
                 :title "Fill the whole display (Escape to exit)"}
        (if fullscreen? "✕" corners)
        [:span {:class "wide"} (if fullscreen? " Exit full screen" " Full screen")]])
     ;; development-only tools (see src/dev)
     (for [[k {:keys [label title action]}] @dev-tools]
       ^{:key k} [:button {:on-click action :title title} label])]))

;; The width the screen's column was dragged to on an earlier visit.
;; (true, so defonce sees a value and doesn't do it again on reload)
(defonce ^:private restored-split
  (do (when-let [w (splitter/saved-width)]
        (swap! db assoc :console-width w))
      true))

(defn app
  "The page: a header, the console (screen and buttons), and the
  inspectors, either beside the screen or (in big-screen mode) in a drawer
  that pulls up over it. The page itself never scrolls; the inspector
  panel scrolls inside itself. Beside the screen, a bar between the two
  drags to give either more room."
  []
  (let [{:keys [theater? error console-width slow]} @db]
    [:div {:class (str "app" (when theater? " theater"))}
     [header]
     [ui/error-boundary
      [:main {:class "app-main"}
       [:div {:class "console-column"
              ;; set by dragging the bar; the stylesheet uses it only in
              ;; the side-by-side layout
              :style (when console-width {"--console-width" (str console-width "px")})}
        [screen-area]
        [touchpad/touchpad]
        [break-notice]
        [:div {:class "console-buttons"}
         [controls]
         [why-no-rewind]
         [sound-and-speed]
         [:div {:class "control-row extra"}
          [immune-view/chooser]
          [overlay-view/chooser]]]
        (when slow
          [c/callout {:kind :warning :class "slow-notice"}
           [:div "This device runs NES.cljs's own console at about " (js/Math.round slow)
            " frames a second, and full speed is 60. jsnes needs less, so it should play better here."]
           [:div {:style {:margin-top "8px" :display "flex" :gap "8px" :flex-wrap "wrap"}}
            [:button {:on-click #(console/use-machine! :jsnes)} "Use jsnes (starts the game again)"]
            [:button {:on-click console/slow-is-ok!} "Keep going"]]])
        (when error
          [c/callout {:kind :error} error])]
       (if theater?
         [drawer db :drawer-height "Inspectors" [inspector]]
         [:<>
          [splitter db :console-width]
          [inspector]])]]]))
