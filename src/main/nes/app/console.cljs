(ns nes.app.console
  "The console the page drives: putting a game in, the loop that keeps it
  running, and the controls (pause, run, step, reset, the buttons).

  The emulator it runs is in nes.app.current, where the views read it.
  The other things the page does with a running game have namespaces of
  their own, which this one calls at the right moments: the breakpoint
  list (nes.app.breakpoints), checking against jsnes (nes.app.checking)
  and watching the bus (nes.app.bus-monitor). Getting a game's bytes from
  a file or a URL is nes.app.loading.

  Only what the page shows (which ROM is loaded, whether it's running)
  goes in `db`."
  (:require [nes.app.audio :as audio]
            [nes.app.breakpoints :as breaks]
            [nes.app.bus-monitor :as bus]
            [nes.app.checking :as checking]
            [nes.app.current :as current]
            [nes.app.pace :as pace]
            [nes.app.performance :as performance]
            [nes.app.rewind :as rewind]
            [nes.app.rewind.immune :as immune]
            [nes.app.screen :as screen]
            [nes.app.sound :as sound]
            [nes.app.state :refer [db]]
            [nes.cartridge :as cart]
            [nes.emulator :as emu]
            [nes.emulator.jsnes :as jsnes]
            [nes.emulator.machine :as machine]
            [nes.rom :as rom]
            [reagent.core :as r]
            [zeropage.disasm :as disasm]))

;; ---------------------------------------------------------------------------
;; Settings that outlast a game: each new emulator is set up with them

;; Whether to record the code/data log (see nes.code-log)
(defonce ^:private code-logging? (atom false))

;; Which CPU runs the game: :jsnes or :cljs (see nes.emulator/CpuChoice)
(defonce ^:private cpu-choice (atom :jsnes))

;; Which emulator to run games on: :nes-cljs (NES.cljs's own console,
;; nes.machine), or :jsnes. Ours, unless the user has chosen jsnes; their
;; choice is remembered between visits. (What the game that's loaded is
;; running on is `:machine` in `db`: see `load-bytes!`.)
(def ^:private machine-key "nes-cljs.machine")

(defn- saved [k] (try (.getItem js/localStorage k) (catch :default _ nil)))
(defn- save! [k v] (try (.setItem js/localStorage k v) (catch :default _ nil)))

(defonce ^:private machine-choice
  (atom (if (= "jsnes" (saved machine-key)) :jsnes :nes-cljs)))

;; The ROM loaded last, as loaded, so switching emulators can load it again
(defonce ^:private last-rom (atom nil))

(defn log-code!
  "Start or stop recording the code/data log, now and for ROMs loaded later."
  [on?]
  (reset! code-logging? on?)
  (when-let [e (current/emulator-instance)] (emu/log-code! e on?))
  (swap! db assoc :code-logging? on?))

(defn use-cpu!
  "Run the game's CPU with :jsnes or :cljs (NES.cljs's own), now and for
  ROMs loaded later."
  [which]
  (reset! cpu-choice which)
  (when-let [e (current/emulator-instance)] (emu/use-cpu! e which))
  (swap! db assoc :cpu which))

(defn machine-in-use
  "Which emulator the game is running on: :jsnes or :nes-cljs. With no
  game loaded, the one the next will use."
  []
  (or (:machine @db) @machine-choice))

(defn clear-code-log! []
  (when-let [e (current/emulator-instance)] (emu/clear-code-log! e)))

(defn code-log
  "The code/data log so far (see nes.emulator/code-log), or nil."
  []
  (some-> (current/emulator-instance) emu/code-log))

;; ---------------------------------------------------------------------------
;; Telling the views to look again (see nes.app.current/inspect-tick)

(def ^:private inspect-interval-ms 100)

(defonce ^:private last-inspect (atom 0))

(defn refresh-inspectors!
  "Tell the views the game has changed. `kind` is :step after one step
  taken while paused, otherwise :tick."
  ([] (refresh-inspectors! :tick))
  ([kind]
   (bus/sample! kind)
   (swap! current/inspect-tick inc)))

;; ---------------------------------------------------------------------------
;; Timing
;;
;; The NES draws about 60.1 frames per second. The browser asks us to draw
;; whenever the monitor refreshes, which might be 60, 120 or 144 times a
;; second. So on each refresh we work out how much time has passed and run
;; however many NES frames fit in it.

(def frame-ms (/ 1000 60.0988))

;; If the tab was in the background (where the browser stops calling us)
;; we don't want to run hundreds of frames to catch up when it comes back.
(def ^:private max-frames-per-tick 4)

(defonce ^:private clock (atom {:last-ts nil :behind-ms 0 :raf-id nil}))

(declare tick paused-tick)

(defn- schedule! []
  ;; Call `tick` through its name (not as a captured value) so hot
  ;; reloading a new version of `tick` takes effect on the next frame.
  (swap! clock assoc :raf-id (js/requestAnimationFrame (fn [ts] (tick ts)))))

(defn running? []
  (= :running (:status @db)))

;; ---------------------------------------------------------------------------
;; Speed
;;
;; Slow motion and fast-forward: at speed 2 we run twice as many frames per
;; second of real time. Sound is muted at any speed but 1 (sped-up or
;; slowed-down sound would need resampling; for now it's just switched off).

(def speeds [0.25 0.5 1 2 4])

(defonce ^:private sound-live? (atom true))

;; Is fast-forward held? (See `rewinding`, below.)
(defonce ^:private hurrying? (atom false))

(defn speed [] (or (:speed @db) 1))

(defn set-speed!
  "Run at `s` times normal speed (see `speeds`)."
  [s]
  (swap! db assoc :speed s)
  (reset! sound-live? (= s 1))
  (audio/clear!)
  s)

(defn- on-audio-sample [left right]
  (when (and @sound-live? (not @hurrying?)) (audio/on-sample! left right)))

;; Something to call before each batch of frames, to read gamepads. Set by
;; nes.app.input (which depends on this namespace, so can't be called directly).
(defonce input-poller (atom nil))

;; ---------------------------------------------------------------------------
;; Stopping

(defn- show-picture-so-far!
  "After stepping: if the PPU is partway through the picture, show it
  as far as it's drawn, with a marker where it's drawing. Otherwise show
  the last finished frame."
  [e]
  (if-let [{:keys [pixels line]} (emu/picture-so-far! e)]
    (screen/draw-partial! pixels line (:dot (emu/ppu-state e)))
    (screen/redraw!)))

(defn- stop-at-breakpoint!
  "A breakpoint went off while running: pause there and say why."
  [hit]
  (breaks/count-hit! hit)
  (checking/stop! "a breakpoint stopped the game partway through a frame")
  (swap! db assoc :status :paused :break hit)
  (audio/clear!)
  (show-picture-so-far! (current/emulator-instance))
  (refresh-inspectors!))

(defn- stop-at-difference!
  "Checking against jsnes found a difference: pause, and show the CPU tab,
  where the difference is."
  []
  (swap! db assoc :status :paused :inspector-tab :cpu)
  (audio/clear!)
  (refresh-inspectors!))

;; ---------------------------------------------------------------------------
;; Keeping up
;;
;; Our console needs a faster device than jsnes does. If this one can't
;; run it at full speed, `:slow` in `db` says how fast it's going, and the
;; page offers jsnes (nes.ui.app).

(def ^:private slow-ok-key "nes-cljs.slow-ok")

(defonce ^:private pace-seen (atom nil))

(defn- watch-pace!
  "The page ran `frames` frames just before time `ts`."
  [ts frames]
  (when (and (= :nes-cljs (:machine @db))
             (= 1 (speed))
             ;; these slow the game down themselves
             (not (checking/compared-frames))
             (not (:slow @db)))
    (let [{:keys [slow? fps]} (swap! pace-seen pace/note ts frames)]
      (when (and slow? (not (saved slow-ok-key)))
        (swap! db assoc :slow fps)))))

(defn slow-is-ok!
  "The user would rather stay on our console: don't mention it again."
  []
  (save! slow-ok-key "yes")
  (swap! db dissoc :slow))

;; The last few instructions run with Step instruction (decoded, see
;; zeropage.disasm), oldest first, so the CPU tab can show where you've just
;; been. Anything else that runs the game (Run, Step frame...) empties it:
;; too much has happened since to call them 'the last few'.
(defonce recent-steps (r/atom []))

(def recent-steps-kept 3)

;; ---------------------------------------------------------------------------
;; Rewinding
;;
;; While a rewind control is held (nes.app.rewind), the loop goes through the
;; frames already played instead of running new ones: back, and forward again
;; up to the last frame that was played. When they're all let go, a running
;; game plays on from there; a paused one stays there. In a running game,
;; forward means fast-forward, unless it's in the middle of all that.

(defn- drawn-over?
  "Is anything drawn over the picture that has to keep up with every frame?"
  []
  (or (seq (:overlays @db)) @immune/choosing?))

;; While moving: {:last-ts, :part, :onward} (:part of a frame still to move,
;; and :onward, of one that what's immune has still to carry on for), and
;; :let-go, when the controls were
(defonce ^:private travel (atom nil))

(defn- stop-travelling! []
  (when @travel
    (reset! travel nil)
    (reset! rewind/status nil)
    (refresh-inspectors!)))

(defn- travel!
  "Move through the frames already played, at `speed` (negative is back). If
  it's a `running?` game, what doesn't rewind carries on in the meantime."
  [ts speed running?]
  (let [e (current/emulator-instance)
        {:keys [last-ts part onward]} @travel
        part (if last-ts
               (+ part (/ (* speed (- ts last-ts)) frame-ms))
               ;; just pressed: one frame straight away, so a tap is a step
               (if (neg? speed) -1 1))
        n (js/Math.trunc part)
        ;; (one at a time: the picture takes that many anyway, but more would
        ;; be more work, so if there isn't time, they're slow)
        onward (min 2 (+ onward (if last-ts (/ (- ts last-ts) frame-ms) 1)))
        frames (if (and running? (>= onward 1)) 1 0)]
    (when-not last-ts
      (checking/stop! "the game was rewound")
      (audio/clear!))
    (when (let [go! #(rewind/move! e % screen/draw! (immune/staying e frames))]
            (or (and (not (zero? n)) (go! n))
                ;; staying here (or there's nowhere further), but they aren't
                (go! 0)))
      (immune/moved! e)
      (reset! recent-steps [])
      ;; whatever stopped it hasn't happened yet
      (when (or (:break @db) (= :crashed (:status @db)))
        (swap! db (fn [d] (cond-> (assoc d :break nil)
                            (= :crashed (:status d)) (assoc :status :paused :error nil)))))
      (when (drawn-over?) (swap! current/frame-tick inc))
      (when (>= (- ts @last-inspect) inspect-interval-ms)
        (reset! last-inspect ts)
        (refresh-inspectors!)))
    (swap! travel assoc :last-ts ts :part (- part n) :onward (- onward frames))
    (when-not (zero? speed)
      (swap! travel dissoc :let-go)
      (reset! rewind/status {:speed speed :frames-back (rewind/frames-back)}))))

(def ^:private turning-round-ms
  "How long a running game waits, once the controls are let go, before it
  plays on: time to get from one to the other. (Playing on forgets the frames
  that came after, so then it's too late.)"
  250)

(defn- turning-round?
  "Are we going through time in a running game, with the controls only just let
  go?"
  [ts]
  (when @travel
    (< (- ts (:let-go (swap! travel update :let-go #(or % ts)))) turning-round-ms)))

(defn- hurry!
  "Fast-forward is held (`on?`), or not."
  [on? speed]
  (when (not= on? @hurrying?)
    (reset! hurrying? on?)
    (audio/clear!)
    (reset! rewind/status nil))
  (when on? (reset! rewind/status {:speed speed})))

(defonce ^:private paused-raf (atom nil))

(defn- schedule-paused! []
  ;; only ever one waiting, however quickly the game stops and starts
  (some-> @paused-raf js/cancelAnimationFrame)
  (reset! paused-raf (js/requestAnimationFrame (fn [ts] (paused-tick ts)))))

(defn- paused-tick
  "The loop while the game is paused (or has crashed): only the rewind
  controls do anything."
  [ts]
  (when (#{:paused :crashed} (:status @db))
    (hurry! false nil)
    (when-let [poll @input-poller] (poll))
    (let [speed (if (rewind/available? (current/emulator-instance)) (rewind/speed ts false) 0)]
      (if (zero? speed) (stop-travelling!) (travel! ts speed false)))
    (schedule-paused!)))

;; Start it whenever the game stops, whatever stopped it
(defonce ^:private paused-loop
  (add-watch db ::paused-loop
             (fn [_ _ {was :status} {now :status}]
               (when (and (#{:paused :crashed} now) (not (#{:paused :crashed} was)))
                 (schedule-paused!)))))

(defn run-frame!
  "Run one frame of the game on the page's emulator, `e`, and remember it
  for rewinding. Returns nil, or a breakpoint hit (as nes.emulator/frame!)."
  [e]
  (or (emu/frame! e)
      (do (rewind/remember! e)
          (immune/notice! e)
          nil)))

;; ---------------------------------------------------------------------------
;; The loop

(declare run-frames!)

(defn- tick [ts]
  (when (running?)
    (try
      (when-let [poll @input-poller] (poll))
      (let [held (rewind/speed ts (not @travel))
            still (fn []
                    (performance/start-again!)
                    (swap! clock assoc :last-ts nil :behind-ms 0)
                    (schedule!))]
        (cond
          (and (not (zero? held))
               (or @travel (neg? held))
               (rewind/available? (current/emulator-instance)))
          (do (hurry! false nil)
              (travel! ts held true)
              (still))

          (and (zero? held) (turning-round? ts))
          (do (travel! ts 0 true)
              (still))

          :else
          (do (stop-travelling!)
              (hurry! (pos? held) held)
              (run-frames! ts (if (pos? held) (max held (speed)) (speed))))))
      (catch :default err
        (js/console.error err)
        (swap! db assoc :status :crashed :error (ex-message err))))))

(defn- run-frames!
  "Run as many frames as have come due by time `ts`, at `s` times normal
  speed."
  [ts s]
  (let [{:keys [last-ts behind-ms]} @clock
        elapsed (* s (if last-ts (- ts last-ts) frame-ms))
        behind (min (+ behind-ms elapsed) (* max-frames-per-tick (max 1 s) frame-ms))
        frames (js/Math.floor (/ behind frame-ms))
        e (current/emulator-instance)
        times #js []]                   ; how long each frame took, in ms
    (when-not last-ts (performance/start-again!))
    (if-let [hit (loop [n frames]
                   (when (pos? n)
                     (let [t (js/performance.now)]
                       (or (run-frame! e)
                           (when (checking/check-frame!) :differs)
                           (do (.push times (- (js/performance.now) t))
                               (recur (dec n)))))))]
      (if (= hit :differs) (stop-at-difference!) (stop-at-breakpoint! hit))
      (do
        (when (and (pos? frames) (drawn-over?))
          (swap! current/frame-tick inc))
        (when (>= (- ts @last-inspect) inspect-interval-ms)
          (reset! last-inspect ts)
          (refresh-inspectors!))
        (when-not @hurrying? (watch-pace! ts frames))
        (performance/note! ts times)
        (swap! clock assoc :last-ts ts :behind-ms (- behind (* frames frame-ms)))
        (schedule!)))))

;; ---------------------------------------------------------------------------
;; Controls

(defn pause! []
  (when-let [id (:raf-id @clock)] (js/cancelAnimationFrame id))
  (when (running?) (swap! db assoc :status :paused))
  (audio/clear!)
  (refresh-inspectors!))

(defn resume! []
  (when (and (current/emulator-instance) (#{:paused} (:status @db)))
    (reset! recent-steps [])
    (swap! db assoc :status :running :break nil)
    (swap! clock assoc :last-ts nil :behind-ms 0)
    (schedule!)))

(defn while-paused!
  "Run `f` on the emulator if it's paused, then refresh the inspectors.
  Returns true if `f` ran."
  [f]
  (when-let [e (and (= :paused (:status @db)) (current/emulator-instance))]
    ;; so the bus sample taken afterwards covers exactly this step
    (bus/discard!)
    ;; whatever stopped us before is old news after a step
    (swap! db assoc :break nil)
    (reset! recent-steps [])
    (try
      (f e)
      (show-picture-so-far! e)
      (catch :default err
        (js/console.error err)
        (swap! db assoc :status :crashed :error (ex-message err))))
    (refresh-inspectors! :step)
    true))

(defn step-frame!
  "Run until the end of the current frame (or a breakpoint), then stay
  paused."
  []
  (while-paused! (fn [e]
                   (if-let [hit (run-frame! e)]
                     (do (breaks/count-hit! hit)
                         (checking/stop! "a breakpoint stopped the game partway through a frame")
                         (swap! db assoc :break hit))
                     (when (checking/check-frame!) (stop-at-difference!))))))

(defn step-instruction!
  "Run exactly one CPU instruction, then stay paused. The instruction is
  remembered in `recent-steps`."
  []
  (checking/stop! "the game was stepped an instruction at a time")
  (let [before @recent-steps
        instr (when-let [e (current/emulator-instance)]
                (disasm/decode #(emu/cpu-peek e %) (:pc (emu/cpu-state e))))]
    (when (while-paused! emu/step-instruction!)
      (reset! recent-steps (vec (take-last recent-steps-kept (conj before instr)))))))

(defn step-scanline-on!
  "Run instructions until the PPU moves on to another scanline (at most a
  frame's worth, in case it never does)."
  [e]
  (let [start (:scanline (emu/ppu-state e))]
    (loop [i 0]
      (when (and (< i 40000)
                 (not (emu/step-instruction! e))
                 (= start (:scanline (emu/ppu-state e))))
        (recur (inc i))))))

(defn step-scanline!
  "Run until the PPU starts the next scanline (about 114 CPU cycles), then
  stay paused."
  []
  (checking/stop! "the game was stepped a line at a time")
  (while-paused! step-scanline-on!))

(defn reset-console! []
  (checking/stop! "Reset was pressed")
  (when-let [e (current/emulator-instance)]
    (emu/press-reset! e)
    (rewind/jumped!)
    (reset! recent-steps [])
    (refresh-inspectors!)
    (when (= :crashed (:status @db))
      (swap! db assoc :status :paused :error nil)
      (resume!))))

(defn button-down! [player button]
  (when-let [e (current/emulator-instance)] (emu/button-down! e player button))
  (checking/button-down! player button))

(defn button-up! [player button]
  (when-let [e (current/emulator-instance)] (emu/button-up! e player button))
  (checking/button-up! player button))

;; ---------------------------------------------------------------------------
;; Changing the game by hand

(defn write!
  "Apply `writes` (a seq of {:space :cpu/:rom :addr :value}, as from
  nes.inspect.lens/writes) to the running game, then refresh the inspectors.
  :cpu writes go to RAM (other addresses can't be poked and are skipped);
  :rom writes patch the cartridge. Returns the writes that worked."
  [writes]
  (checking/stop! "memory was changed by hand")
  (rewind/jumped!)
  (when-let [e (current/emulator-instance)]
    (let [done (filterv (fn [{:keys [space addr value]}]
                          (case space
                            :cpu (emu/cpu-poke! e addr value)
                            :rom (emu/rom-poke! e addr value)
                            false))
                        writes)
          rom-changes (count (filter #(= :rom (:space %)) done))]
      (when (pos? rom-changes)
        (swap! db update-in [:rom :patched] (fnil + 0) rom-changes))
      (refresh-inspectors! :step)
      done)))

(defn poke-tiles!
  "Change bytes of tile graphics in the running game: `writes` is a seq
  of [ppu-address value] (see nes.inspect.chr/pixel-writes). Returns where the
  changes went: :rom (into the cartridge too), :live (only the PPU's
  memory), or nil if nothing was written. See emu/tile-poke!."
  [writes]
  (checking/stop! "tiles were changed by hand")
  (rewind/jumped!)
  (when-let [e (current/emulator-instance)]
    (let [results (doall (keep (fn [[addr value]] (emu/tile-poke! e addr value)) writes))
          in-rom (count (filter #{:rom} results))]
      (when (pos? in-rom)
        (swap! db update-in [:rom :patched] (fnil + 0) in-rom))
      (refresh-inspectors! :step)
      (cond (pos? in-rom) :rom
            (seq results) :live))))

(defn download-rom!
  "Save the cartridge, with any changes made to it, as a .nes file."
  []
  (when-let [e (current/emulator-instance)]
    (let [name (-> (get-in @db [:rom :name] "game.nes") (.replace (js/RegExp. "\\.nes$" "i") ""))
          url (js/URL.createObjectURL (js/Blob. #js [(emu/rom-file e)]
                                                #js {:type "application/octet-stream"}))
          a (js/document.createElement "a")]
      (set! (.-href a) url)
      (set! (.-download a) (str name " (patched).nes"))
      (.click a)
      (js/setTimeout #(js/URL.revokeObjectURL url) 1000))))

;; ---------------------------------------------------------------------------
;; Save states

(defn- can-save!
  "The emulator running now, or throws if it can't save its state."
  []
  (let [e (current/emulator-instance)]
    (cond
      (nil? e) (throw (ex-info "No game is loaded." {}))
      (satisfies? emu/SaveState e) e
      :else (throw (ex-info "Only NES.cljs's own console can save its state, and this game is running on jsnes." {})))))

(defn save-state
  "The game's whole state right now, as a value for `restore-state!`.
  `options` as for nes.save-state/save."
  ([] (save-state nil))
  ([options]
   (assoc (emu/save-state (can-save!) options) :rom (get-in @db [:rom :sha1]))))

(defn restore-state!
  "Go back to a `state` from `save-state`. The game goes on running from
  there, or stays paused there."
  [state]
  (let [e (can-save!)]
    (when-not (= (:rom state) (get-in @db [:rom :sha1]))
      (throw (ex-info "That state is from another game." {:state (:rom state)})))
    (checking/stop! "the game went back to a saved state")
    (emu/restore-state! e state)
    (rewind/jumped!)
    (reset! recent-steps [])
    (audio/clear!)
    (when (= :crashed (:status @db)) (swap! db assoc :status :paused :error nil))
    (when (= :paused (:status @db))
      (swap! db assoc :break nil)
      (show-picture-so-far! e))
    (bus/discard!)
    (refresh-inspectors! :step)
    (:status @db)))

(defn fork
  "Another emulator carrying on from this moment, apart from the page's."
  []
  (emu/fork (can-save!)))

;; ---------------------------------------------------------------------------
;; Putting a game in

(defn load-bytes!
  "Insert the ROM in `bytes` (a Uint8Array) and start it running.
  `rom-name` is just for display. (nes.app.loading gets the bytes from
  files, URLs and zips.)

  It runs on `:on` (:nes-cljs or :jsnes) if that's given, or else on the
  user's choice. But a cartridge type our console doesn't have always runs
  on jsnes. `:machine` in `db` says which it is, and `:needs-jsnes?` whether
  that's the cartridge's doing."
  [rom-name ^js bytes & {:keys [on]}]
  (pause!)
  (checking/stop! "another game was loaded")
  (reset! last-rom {:name rom-name :bytes bytes})
  (if-let [header (rom/parse-header bytes)]
    (try
      (let [on-frame (fn [pixels]
                       (screen/draw! pixels)
                       (checking/keep-picture! pixels))
            ours? (cart/supported? (:mapper header))
            which (if ours? (or on @machine-choice) :jsnes)
            e ((if (= which :nes-cljs) machine/create jsnes/create) {:on-frame on-frame})]
        (reset! pace-seen nil)
        (emu/set-audio-sink! e on-audio-sample)
        (emu/mute-channels! e (sound/muted))
        (emu/load-rom! e bytes)
        (bus/attach! e)
        (emu/set-breakpoints! e (breaks/breakpoints))
        (emu/log-code! e @code-logging?)
        (emu/use-cpu! e @cpu-choice)
        (current/set-emulator! e)
        (rewind/clear!)
        (immune/clear!)
        (reset! recent-steps [])
        (swap! db assoc
               :rom {:name rom-name :size (.-length bytes) :header header
                     :sha1 (rom/rom-hash bytes)}
               :machine which
               :needs-jsnes? (not ours?)
               :slow nil
               :status :paused
               :overlays #{}
               :error nil)
        (resume!))
      (catch :default err
        (screen/clear!)
        (current/set-emulator! nil)
        (rewind/clear!)
        (swap! db assoc :rom nil :status :empty
               :error (str "Couldn't load " rom-name ": " (ex-message err)))))
    (swap! db assoc :error (str rom-name " isn't an iNES (.nes) file."))))

(defn run-on!
  "Start the loaded game again from power on, on :jsnes or :nes-cljs
  (NES.cljs's own console). Just this game: the next one runs on the
  user's choice as usual."
  [which]
  (when-let [{:keys [name bytes]} @last-rom]
    (let [about (select-keys (:rom @db) [:archive :archive-roms :archive-entry :names :treat-as])]
      (load-bytes! name bytes :on which)
      ;; what we knew about it that isn't in the file
      (when (:rom @db) (swap! db update :rom merge about)))))

(defn use-machine!
  "The user's choice: run games on :jsnes or :nes-cljs from now on, and
  the next time they visit. The game loaded now starts again on it."
  [which]
  (reset! machine-choice which)
  (save! machine-key (name which))
  (if @last-rom
    (run-on! which)
    (swap! db assoc :machine which)))

(defn compare!
  "Start the loaded game again on our console, with jsnes beside it, fed
  the same buttons; after every frame, compare their RAM and pictures (see
  nes.app.checking), and pause at the first difference."
  []
  (when-let [{:keys [name bytes]} @last-rom]
    (load-bytes! name bytes :on :nes-cljs)
    (when-let [ours (current/emulator-instance)]
      (checking/start! ours bytes))))
