(ns nes.ui.lens
  "The Lens tab: the loaded game's variables, named and decoded by its lens
  (see nes.inspect.lens), updating live."
  (:require [reagent.core :as r]
            [nes.ui.breakpoints :refer [stop-on-write-button]]
            [nes.app.console :as console]
            [nes.app.current :as current]
            [nes.app.lens-files :as lens-files]
            [nes.app.loading :as loading]
            [zeropage.disasm :refer [hex]]
            [nes.inspect.lens :as lens]
            [nes.inspect.lens-file :as lens-file]
            [nes.ui.components :as c]
            [nes.ui.memory :as memory-view]
            [nes.inspect.snapshot :as snapshot]
            [nes.app.state :refer [db dev-tools]]))

(def ^:private muted {:color "#57606a"})
(def ^:private mono {:font-family "ui-monospace, Menlo, Consolas, monospace"})

;; The previous refresh's values, so changed ones can be highlighted.
(defonce ^:private previous (atom {:tick nil :lens nil :values nil :changed #{}}))

(defn- track-changes
  "Remember lens `lens-name`'s `values` for this `tick`; return the set of
  keys that changed since the last tick. (Switching lenses starts afresh.)"
  [tick lens-name values]
  (let [{prev-tick :tick prev-lens :lens prev :values changed :changed} @previous]
    (if (and (= tick prev-tick) (= lens-name prev-lens))
      changed
      (let [changed (if (and prev (= lens-name prev-lens))
                      (set (filter #(not= (get prev %) (get values %)) (keys values)))
                      #{})]
        (reset! previous {:tick tick :lens lens-name :values values :changed changed})
        changed))))

;; ---------------------------------------------------------------------------
;; Showing values

(declare value-view)

(defn- scalar? [v] (or (number? v) (boolean? v) (string? v) (keyword? v) (nil? v)))

(defn- table-of-maps
  "A vector of maps with the same keys, as a table."
  [rows]
  (let [cols (keys (first rows))]
    [:table {:style {:border-collapse "collapse" :font-size "12px"}}
     [:thead
      [:tr (for [c cols] ^{:key c} [:th {:style (merge muted {:text-align "left" :padding "0 10px 2px 0"
                                                              :font-weight "normal"})}
                                    (name c)])]]
     [:tbody
      (for [[i row] (map-indexed vector rows)]
        ^{:key i}
        [:tr (for [c cols] ^{:key c} [:td {:style {:padding "0 10px 0 0"}} [value-view (get row c)]])])]]))

(defn value-view
  "A decoded value, shown as readably as we can manage."
  [v]
  (cond
    ;; fixed-point values have fractions: three decimal places is plenty
    (and (number? v) (not (int? v))) [:span {:style mono} (js/parseFloat (.toFixed v 3))]
    (number? v) [:span {:style mono} v (when (> v 9) [:span {:style muted} " " (hex v (if (< v 256) 2 4))])]
    (true? v) [:span {:style {:color "#1a7f37"}} "✓ yes"]
    (false? v) [:span {:style muted} "✗ no"]
    (nil? v) [:span {:style muted} "–"]
    (string? v) [:span v]
    (keyword? v) [:span (name v)]
    (and (map? v) (every? scalar? (vals v)))
    [:span (interpose " · " (for [[k x] v] ^{:key k} [:span [:span {:style muted} (name k) " "] [value-view x]]))]
    (and (sequential? v) (empty? v)) [:span {:style muted} "none"]
    (and (sequential? v) (every? string? v))
    [:div {:style (merge mono {:font-size "12px" :white-space "pre"})}
     (for [[i line] (map-indexed vector v)] ^{:key i} [:div line])]
    (and (sequential? v) (every? map? v) (apply = (map (comp set keys) v)))
    [table-of-maps v]
    (and (sequential? v) (every? scalar? v))
    [:span {:style mono} "[" (interpose " " (map str v)) "]"]
    :else [:code (pr-str v)]))

(defn- address-link [addr]
  (when addr
    [:a {:href "#" :title "Show in the Memory tab"
         :on-click (fn [e]
                     (.preventDefault e)
                     (memory-view/show! :cpu (- addr (mod addr 16)))
                     (swap! db assoc :inspector-tab :memory))}
     (hex addr 4)]))

(defn- spec-view
  "Where a field comes from: its type, and an address you can click to see
  it in the Memory tab (or, for ROM, its offset in the .nes file)."
  [[type addr & args :as spec]]
  (case type
    :fn [:span {:style muted} "computed"]
    :screen-text [:span {:style muted} "screen text"]
    :rom (let [[t _ & more] addr
               offset (first (lens/addresses addr))]
           [:span {:style mono}
            [:span {:style {:background "#fbefff" :color "#8250df" :border-radius "3px"
                            :padding "0 3px" :margin-right "4px"}
                    :title "Read from the cartridge. Changing it changes the game itself (until you load another ROM)."}
             "ROM"]
            (name t) " "
            [:span {:title "Offset in the .nes file (counting its 16-byte header)"}
             "0x" (.padStart (.toUpperCase (.toString offset 16)) 5 "0")]
            (when (#{:array :text} t) [:span {:style muted} " ×" (first more)])])
    (:table :count) [:span {:style muted} "table at " [address-link (first (lens/addresses spec))]]
    (:split :adjust :sum :group :enum :part)
    (let [addrs (distinct (lens/addresses spec))]
      [:span {:style mono}
       (name type)
       (for [a (take 3 addrs)] ^{:key a} [:<> " " [address-link a]])
       (when (> (count addrs) 3) [:span {:style muted} " ..."])
       (when (= 1 (count addrs)) [:<> " " [stop-on-write-button (first addrs)]])])
    [:span {:style mono}
     (name type) " "
     [address-link addr]
     (when (and (seq args) (not (#{:bits :text :flags} type)))
       [:span {:style muted} " "
        (if (= type :struct)
          ;; (a long list of names would push the values off the screen,
          ;; and they're shown with the values anyway)
          (let [names (vec (take-nth 2 (first args)))]
            (if (> (count names) 3) (str "×" (count names)) (pr-str names)))
          (pr-str (first args)))])
     " " [stop-on-write-button addr]]))

;; ---------------------------------------------------------------------------
;; Changing values

(defn- parse-number
  "A number typed by a person: 42, $2A, 0x2A or (for fixed-point values)
  1.5. nil if it isn't one."
  [text]
  (let [t (.trim (str text))]
    (cond
      (re-matches #"(\$|0x|0X)[0-9a-fA-F]+" t) (js/parseInt (.replace t (js/RegExp. "^(\\$|0x)" "i") "") 16)
      (re-matches #"-?\d+" t) (js/parseInt t 10)
      (re-matches #"-?\d*\.\d+" t) (js/parseFloat t))))

(defn- unwrap [[type inner :as spec]] (if (= type :rom) inner spec))

(defn- commit!
  "Write `value` into field `spec` (at `path`) of the running game."
  [spec path value]
  (when-let [e (current/emulator-instance)]
    (when-let [ws (lens/writes (snapshot/capture e) spec path value)]
      (console/write! ws))))

(defn- editor
  "A value that turns into an input when clicked. `kind` is :number,
  :text, or {:options [...]} for a fixed list."
  [_ _ _ _]
  (let [editing (r/atom nil)]   ; the text being typed, or nil
    (fn [spec path value kind]
      (let [rom? (= :rom (first spec))
            done! (fn [] (reset! editing nil))
            save! (fn [text]
                    (let [v (case kind
                              :number (parse-number text)
                              :text text
                              text)]
                      (when (some? v) (commit! spec path v))
                      (done!)))]
        (cond
          (map? kind)
          [:select {:value (str value)
                    :title (if rom? "Change it in the cartridge" "Change it")
                    :on-change #(commit! spec path (let [v (.. % -target -value)]
                                                     (or (some (fn [o] (when (= v (str o)) o)) (:options kind)) v)))
                    :style {:font-size "13px"}}
           (for [o (distinct (cons value (:options kind)))]
             ^{:key (str o)} [:option {:value (str o)} (str o)])]

          @editing
          [:input {:value @editing :auto-focus true
                   :style (merge mono {:width (if (= kind :text) "200px" "70px") :font-size "13px"})
                   :on-change #(reset! editing (.. % -target -value))
                   :on-blur #(save! @editing)
                   :on-key-down (fn [e]
                                  (case (.-key e)
                                    "Enter" (save! @editing)
                                    "Escape" (done!)
                                    nil)
                                  ;; keep the game from seeing these keys
                                  (.stopPropagation e))}]

          :else
          [:span {:on-click #(reset! editing (str value))
                  :title (str "Click to change" (when rom? " (in the cartridge!)"))
                  :style {:cursor "pointer" :border-bottom (str "1px dashed " (if rom? "#8250df" "#8c959f"))}}
           [value-view value]])))))

(defn- scalar-editor [spec path value]
  (let [[type _ & args] (unwrap spec)
        ;; the type at `path` within an :array or :struct
        elem (fn elem [[t & a :as sp] p]
               (if (empty? p)
                 sp
                 (case t
                   :array (let [e (second (rest a))] (elem (if (vector? e) (into [(first e) 0] (rest e)) [e 0]) (rest p)))
                   :struct (let [fields (second a)
                                 e (some (fn [[k ft]] (when (= k (first p)) ft)) (partition 2 fields))]
                             (elem (if (vector? e) (into [(first e) 0] (rest e)) [e 0]) (rest p)))
                   :group (elem (some (fn [[k field]] (when (= k (first p)) field)) (first a)) (rest p))
                   sp)))
        [t _ names] (elem (unwrap spec) path)]
    (case t
      (:bool :bit) [:input {:type "checkbox" :checked (boolean value)
                            :on-change #(commit! spec path (not value))}]
      :enum [editor spec path value {:options (vec (vals names))}]
      :text [editor spec path value :text]
      [editor spec path value :number])))

(defn- field-value
  "A field's value, editable where the field allows it."
  [spec value]
  (let [[type _ & args] (unwrap spec)
        part-editable? #(lens/editable? spec %)]
    (cond
      (lens/editable? spec)
      [scalar-editor spec [] value]

      (and (= type :bits) (map? value))
      [:span (for [[k on?] value]
               ^{:key k}
               [:label {:style {:margin-right "10px" :white-space "nowrap" :cursor "pointer"}}
                [:input {:type "checkbox" :checked (boolean on?)
                         :on-change #(commit! spec [k] (not on?))}]
                (name k)])]

      (and (= type :group) (map? value))
      [:span (interpose " · "
                        (for [[k v] value]
                          ^{:key k}
                          [:span {:style {:white-space "nowrap"}}
                           [:span {:style muted} (name k) " "]
                           (if (part-editable? [k]) [scalar-editor spec [k] v] [value-view v])]))]

      (and (= type :struct) (map? value) (part-editable? [(ffirst value)]))
      [:span (interpose " · "
                        (for [[k v] (let [order (take-nth 2 (first args))]
                                      (map (fn [k] [k (get value k)]) order))]
                          ^{:key k}
                          [:span {:style {:white-space "nowrap"}}
                           [:span {:style muted} (name k) " "]
                           [scalar-editor spec [k] v]]))]

      (and (= type :array) (vector? value) (seq value) (part-editable? [0]))
      [:span {:style mono} "["
       (interpose " " (for [[i v] (map-indexed vector value)]
                        ^{:key i} [scalar-editor spec [i] v]))
       "]"]

      :else [value-view value])))

;; ---------------------------------------------------------------------------

(defn- borrow
  "For a ROM we don't recognise: use the lenses of a game we do."
  []
  [:p
   "If this is a different version of one of these games, its lenses may still fit: "
   [:select {:class "treat-as" :value ""
             :on-change #(swap! db assoc-in [:rom :treat-as] (.. % -target -value))}
    [:option {:value ""} "Use the lenses for..."]
    (for [{:keys [sha1 title]} (lens/known-games)]
      ^{:key sha1} [:option {:value sha1} title])]])

(defn- borrowed
  "Above lenses that are for another version."
  [{:keys [treat-as]}]
  [:p {:style (merge muted {:font-size "13px" :margin "0 0 8px"})}
   "These lenses are for " [:b (some #(when (= treat-as (:sha1 %)) (:title %)) (lens/known-games))]
   ", and this file is something else, so some may be wrong. "
   [:button {:on-click #(swap! db update :rom dissoc :treat-as)} "Stop using them"]])

(defn- guide-link [& words]
  ;; (in a tab of its own, as leaving this page would end the game)
  (into [:a {:href "lenses.html" :target "_blank"}] words))

(defn- no-lens [{:keys [sha1]}]
  [:div {:style {:font-size "14px" :background "#f6f8fa" :border "1px solid #d0d7de"
                 :border-radius "6px" :padding "8px 12px" :margin-bottom "12px"}}
   [:p {:style {:margin-top 0}}
    "This game has no lens of its own yet. "
    "A lens names the bytes where a game keeps its state, so you can see "
    "\"lives: 3\" instead of \"$075A = $03\"."]
   [:p "Games are recognised by their contents, not the file's name, and this file's (its SHA-1 is "
    [:code {:style {:word-break "break-all"}} sha1] ") aren't ones we know."]
   [borrow]
   [:p {:style {:margin-bottom 0}}
    "Or you can write one: \"Start a new one\", below, gives you a file that's already for this game, and "
    [guide-link "the guide"] " explains what to put in it."]])

(defn- copy-button [_]
  (let [copied? (r/atom false)]
    (fn [text]
      [:button {:title "Copy this lens as a lens file (EDN)"
                :on-click (fn []
                            (-> (js/navigator.clipboard.writeText text)
                                (.then (fn []
                                         (reset! copied? true)
                                         (js/setTimeout #(reset! copied? false) 1500)))))}
       (if @copied? "Copied ✓" "Copy as EDN")])))

(def ^:private box
  {:font-size "14px" :border "1px solid #d0d7de" :border-radius "6px" :padding "8px 12px"})

(defn- into-view! [^js el]
  (some-> el (.scrollIntoView #js {:block "nearest"})))

(defn- refused
  "What's wrong with a lens file that isn't being used."
  []
  (when-let [{:keys [name problems before?]} @lens-files/refused]
    [c/callout {:kind :error :class "lens-refused" :ref into-view!
                :style {:margin-top "10px" :font-size "14px"}}
     [:div {:style {:display "flex" :justify-content "space-between" :gap "12px"}}
      [:b {:style {:overflow-wrap "anywhere"}} name " isn't being used"]
      [:button {:on-click #(do (lens-files/dismiss!) (swap! db assoc :error nil)) :aria-label "Dismiss"} "×"]]
     (into [:ul {:style {:margin "6px 0" :padding-left "20px" :overflow-wrap "anywhere"}}]
           (for [p problems] [:li p]))
     [:div "Fix it and open it again."
      (when before? " Until then, the one you opened before is still in use.")
      " " [guide-link "The guide"] " has what each kind of field needs."]]))

(defn- files
  "Lens files of the user's own: which are open, and buttons to open and
  start one."
  []
  (let [{:keys [sha1 name] :as rom} (:rom @db)
        opened @lens-files/opened]
    [:div {:class "lens-files" :style (merge box {:margin-top "20px"})}
     [:div {:style {:display "flex" :gap "6px 8px" :flex-wrap "wrap" :align-items "center"}}
      [:b {:style {:margin-right "4px"}} "Lens files"]
      [c/file-button {:accept ".edn"
                      :title "A lens file (.edn), yours or somebody else's. They're only data: opening one never runs any code."
                      :on-files loading/load-files!}
       "Open a lens file…"]
      (when sha1
        [:button {:title "Download a small lens file for this game, to fill in"
                  :on-click #(lens-files/download! (lens-files/file-name-for name)
                                                   (lens-file/starter sha1 (.replace name (js/RegExp. "\\.nes$" "i") "")))}
         "Start a new one"])
      [guide-link "How to write a lens"]]
     [refused]
     (when (seq opened)
       [:ul {:style {:list-style "none" :margin "10px 0 0" :padding 0}}
        (for [{:keys [name roms] :as entry} opened]
          ^{:key name}
          [:li {:style {:display "flex" :gap "8px" :align-items "baseline" :padding "3px 0"}}
           [:button {:on-click #(lens-files/close! name) :aria-label (str "Close " name)
                     :title "Stop using this file (it isn't deleted from your computer)"} "×"]
           [:span {:style {:overflow-wrap "anywhere"}}
            [:code name] " "
            [:span {:style muted}
             (if (lens-files/fits? entry)
               "in use"
               (str "for " (.join (into-array (distinct (vals roms))) ", ")
                    (if rom ", not this game" ", when you load it")))]]])])
     [:p {:style (merge muted {:font-size "13px" :margin "8px 0 0"})}
      "To change a lens, download it, edit the file, and open it here again. "
      "The files you open stay in this browser, and are here on your next visit."]]))

(defn- picker [lenses current]
  [:div {:style {:display "flex" :gap "6px" :flex-wrap "wrap" :margin-bottom "8px"}}
   (for [{:keys [name matched-by file]} lenses
         :let [on? (= name current)]]
     ^{:key name}
     [:button {:on-click #(swap! db assoc :lens-name name)
               :title (str (case matched-by
                             :sha1 "For this game (matched by its SHA-1)"
                             :file-name "For this game (matched by file name)"
                             :borrowed "For another version of this game"
                             :any "For every game")
                           (when file (str ", from " file)))
               :style {:border-radius "12px" :padding "2px 12px" :cursor "pointer"
                       :border (if on? "1px solid #0969da" "1px solid #d0d7de")
                       :background (if on? "#ddf4ff" "white")
                       :color (if (= matched-by :any) "#57606a" "#24292f")
                       :font-weight (when on? "bold")}}
      (when file "📄 ") name])])

(defn- wide?
  "Values shown as a table get a row of their own, the full width."
  [v]
  (and (sequential? v) (seq v) (every? map? v)))

(defn- fields-table [fields values changed]
  [:table {:class "lens-fields" :style {:border-collapse "collapse" :font-size "14px" :width "100%"}}
   [:tbody
    (for [[k spec] fields
          :let [v (get values k)
                bg (when (changed k) "#fff8c5")
                label-cells [:<>
                             [:td {:style {:padding "6px 12px 6px 0" :vertical-align "top" :font-weight "bold"
                                           :white-space "nowrap"}}
                              (name k)]
                             [:td {:style {:padding "6px 12px 6px 0" :vertical-align "top" :white-space "nowrap"
                                           :font-size "12px"}}
                              [spec-view spec]]]]]
      (if (wide? v)
        ^{:key k}
        [:<>
         [:tr {:style {:border-top "1px solid #eaeef2" :background bg}}
          label-cells [:td]]
         [:tr {:style {:background bg}}
          [:td {:col-span 3 :style {:padding "0 0 8px 12px"}} [field-value spec v]]]]
        ^{:key k}
        [:tr {:style {:border-top "1px solid #eaeef2" :background bg}}
         label-cells
         [:td {:style {:padding "6px 0" :vertical-align "top" :width "100%"}}
          [field-value spec v]]]))]])

(defn lens-view []
  (let [tick @current/inspect-tick
        rom (:rom @db)
        portal (:portal @dev-tools)]
    (if-let [e (current/emulator-instance)]
      (let [lenses (lens/lenses-for rom)
            own? (some #(not= :any (:matched-by %)) lenses)
            {:keys [name doc fields matched-by file] :as current}
            (or (some #(when (= (:lens-name @db) (:name %)) %) lenses)
                (first lenses))
            s (snapshot/capture e)
            values (lens/interpret fields s)
            changed (track-changes tick name values)
            source #(lens/source current (:sha1 rom) (.replace (:name rom) (js/RegExp. "\\.nes$" "i") ""))]
        [:div
         (when-not own? [no-lens rom])
         (when (some #(= :borrowed (:matched-by %)) lenses) [borrowed rom])
         [:div {:style {:display "flex" :justify-content "space-between" :align-items "flex-start"
                        :gap "12px" :flex-wrap "wrap"}}
          [picker lenses name]
          [:div {:style {:display "flex" :gap "6px"}}
           [copy-button (source)]
           [:button {:title "Download this lens as a lens file, to change or to share"
                     :on-click #(lens-files/download! (lens-files/file-name-for name) (source))}
            "Download"]
           (when portal
             [:button {:on-click #(tap> values) :title "Send these values to tap> (Portal)"}
              "tap> values"])]]
         [:p {:style (merge muted {:margin "0 0 8px" :font-size "13px"})}
          (when doc [:span doc " "])
          (when file [:span "From your file " [:code file] ". "])
          (case matched-by
            :file-name "(Matched by file name: copy it as a lens file to match by the ROM's hash instead.) "
            nil)
          "Values that just changed are highlighted."]
         [fields-table fields values changed]
         [files]])
      [:div
       [:p {:style muted} "Load a ROM to see its lenses."]
       [files]])))
