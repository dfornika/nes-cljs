(ns nes.repl
  "Tools for exploring the running NES from a ClojureScript REPL.

  Connect a REPL to the browser tab (with the page open):

    npx shadow-cljs cljs-repl app     ; or, from a Clojure REPL:
    (shadow.cljs.devtools.api/repl :app)

  The REPL starts in this namespace. A tour:

    (regs)                   ; CPU registers
    (rd 0x0010)              ; read one byte  -> 43
    (rd 0x0010 8)            ; read 8 bytes   -> [43 0 0 ...]
    (hexdump 0x0000)         ; print 128 bytes as hex
    (poke! 0x0010 0x2A)      ; write RAM
    (pause!) (step!) (step! 10) (line!) (line! 8) (frame!) (frame! 60) (resume!)
    (speed! 0.25)            ; slow motion (or 2, 4 to fast-forward)
    (press! :start)          ; tap a button
    (dis)                    ; disassemble from the program counter

    (def a (snap))           ; the whole machine as a value
    ;; ...do something in the game...
    (def b (snap))
    (diff a b)               ; which bytes changed?
    (search [a b] (fn [before after] (= after (inc before))))

    (def then (save))        ; everything needed to carry on from here
    ;; ...play on...
    (restore! then)          ; and back
    (what-if 60 :right :a)   ; a snapshot of the next second, if you held
                             ; right and A (the game itself doesn't move)

    (break! :write 0x003F)   ; pause when the game writes $003F
    (break! 0xC123)          ; pause before running the instruction at $C123
    (why) (dis) (continue!)  ; why it stopped, the code there, and carry on
    (breaks) (unbreak!)      ; list, or remove all, breakpoints

    (look)                   ; the game's state through its lenses
    (lenses)                 ; which lenses the loaded game has
    (lens! \"Player\" {:lives [:u8 0x075A]})  ; try out a lens; it shows in the Lens tab
    (lens-source \"Player\")   ; print it as code to paste into a file

    (load! \"catch\")         ; a sample game, with its names (resources/public/roms/cartridj)
    (load! \"roms/croom/croom.nes\")   ; or any ROM the site serves
    (overlay! \"Box\" {:x [:u8 0x86] :y [:u8 0xCE]}      ; draw over the picture, from memory
              (fn [{:keys [x y]}] [[:rect {:x x :y y :w 16 :h 16}]]))
    (tile 0x2A)              ; a tile, as text: [\"..1111..\" ...]
    (tile! 0x2A [\"..1111..\" ...])   ; ...and drawn from text (or paint in the Tiles tab)
    (syms)                   ; a game with a names file has names: its labels and variables
    (rd :player/x)           ; ...which work wherever an address does
    (break! :write :color) (dis :main)

  Reading never has side effects: `rd` on an I/O register like $2002
  returns nil instead of disturbing the hardware."
  (:require [clojure.string :as str]
            [nes.app.console :as console]
            [nes.app.breakpoints :as breaks]
            [nes.app.current :as current]
            [nes.app.loading :as loading]
            [nes.breakpoints :as bp]
            [nes.inspect.chr :as chr]
            [nes.code-log :as code-log]
            [zeropage.disasm :as disasm]
            [nes.inspect.debug-info :as debug-info]
            [nes.emulator :as emu]
            [nes.inspect.lens :as lens]
            [nes.inspect.overlay :as overlay]
            ;; game-specific lenses register themselves when loaded
            [nes.inspect.lenses.batman]
            [nes.inspect.lenses.castlevania]
            [nes.inspect.lenses.croom]
            [nes.inspect.lenses.final-fantasy]
            [nes.inspect.lenses.megaman2]
            [nes.inspect.lenses.megaman3]
            [nes.inspect.lenses.metroid]
            [nes.inspect.lenses.ninja-gaiden]
            [nes.inspect.lenses.ninja-gaiden-2]
            [nes.inspect.lenses.punch-out]
            [nes.inspect.lenses.smb]
            [nes.inspect.lenses.smb2]
            [nes.inspect.lenses.smb3]
            [nes.inspect.lenses.zelda]
            [nes.inspect.snapshot :as snapshot]
            [nes.app.state :refer [db]]
            [nes.inspect.text-table :as text-table]))

(defn- emulator []
  (or (current/emulator-instance)
      (throw (ex-info "No ROM loaded yet. Open one in the page first." {}))))

(defn hex
  "`n` as a hex string: (hex 42) => \"$2A\". Widths: 2 digits under 256,
  otherwise 4."
  ([n] (hex n (if (< n 256) 2 4)))
  ([n width] (disasm/hex n width)))

;; ---------------------------------------------------------------------------
;; Names
;;
;; A game that comes with a names file (see nes.inspect.debug-info and `load!`)
;; has names for its variables and the labels in its code. Wherever these tools take a CPU address, they take
;; a name too: (rd :player/x), (break! :main), (dis :nmi).

(defn- symbol-table []
  (debug-info/table-for (get-in @db [:rom :sha1])))

(defn sym
  "The address of a name in the loaded game: (sym :player/x) => 4.
  Numbers come back as they are."
  [x]
  (if (number? x)
    x
    (or (debug-info/address (symbol-table) x)
        (throw (ex-info (str "The loaded game has nothing called " (pr-str x)
                             (when-not (symbol-table) ". (Only games with a names file have names: see load!)"))
                        {:name x})))))

(defn syms
  "The loaded game's names and their addresses (as hex), sorted by
  address. nil for a game with none."
  []
  (when-let [t (symbol-table)]
    (mapv (fn [[n a]] [n (hex a 4)]) (sort-by (juxt val key) (:addresses t)))))

;; ---------------------------------------------------------------------------
;; Memory and registers

(defn rd
  "Read the byte at CPU address `addr` (a number or a name), or `n` bytes
  from there. nil for addresses that can't be read without side effects
  (I/O)."
  ([addr] (emu/cpu-peek (emulator) (sym addr)))
  ([addr n] (let [addr (sym addr)] (mapv #(emu/cpu-peek (emulator) (+ addr %)) (range n)))))

(defn rd-ppu
  "Read the byte at PPU address `addr`, or `n` bytes from there."
  ([addr] (emu/ppu-peek (emulator) addr))
  ([addr n] (mapv #(emu/ppu-peek (emulator) (+ addr %)) (range n))))

(defn poke!
  "Write `value` (and any more values, to the following addresses) into
  RAM at CPU address `addr`. Only RAM and cartridge RAM can be poked."
  [addr value & more]
  (let [e (emulator)
        addr (sym addr)]
    (doseq [[i v] (map-indexed vector (cons value more))
            :let [a (+ addr i)]]
      (when-not (emu/cpu-poke! e a v)
        (throw (ex-info (str "Can't poke " (hex a 4) ": only RAM ($0000-$1FFF) "
                             "and cartridge RAM ($6000-$7FFF) can be written")
                        {:addr a}))))
    (console/refresh-inspectors!)
    (rd addr (inc (count more)))))

(defn regs
  "The CPU's registers, with the status flags spelled out, and the next
  instruction."
  []
  (let [e (emulator)
        {:keys [p pc] :as cpu} (emu/cpu-state e)]
    (assoc cpu
           :flags (snapshot/decode-flags p)
           :next (disasm/text (disasm/decode #(emu/cpu-peek e %) pc)
                              (debug-info/namer (symbol-table))))))

;; ---------------------------------------------------------------------------
;; Running

(defn pause! [] (console/pause!) (:status @db))
(defn resume! [] (console/resume!) (:status @db))

(defn speed!
  "Run at `s` times normal speed: one of 0.25, 0.5, 1, 2, 4."
  [s]
  (console/set-speed! s))

(defn- paused!
  "Pause (if running) and run `f` on the emulator."
  [f]
  (when (= :running (:status @db)) (console/pause!))
  (when-not (console/while-paused! f)
    (throw (ex-info "Can't step: no ROM loaded, or the game has crashed." {:status (:status @db)}))))

(defn step!
  "Pause, and run `n` CPU instructions (default 1). Returns the registers."
  ([] (step! 1))
  ([n]
   (paused! (fn [e] (dotimes [_ n] (emu/step-instruction! e))))
   (regs)))

(defn break!
  "Pause the game when something happens:

    (break! 0xC123)                  ; before running the instruction at $C123
    (break! :write 0x003F)           ; when $003F is written
    (break! :read 0x2002)            ; when $2002 is read
    (break! :access [0x0300 0x033F]) ; on any read or write in a range
    (break! :write 0x003F {:value 0}) ; only when 0 is written
    (break! :write 0x0055 {:when (fn [{:keys [value]}] (> value 200))})
    (break! :main) (break! :write :player/x)   ; names, in games that have them

  Returns the breakpoint's id. While running, the game pauses there; use
  (why) to see what happened and (continue!) to carry on."
  ([addr] (break! :exec addr))
  ([kind addr] (break! kind addr {}))
  ([kind addr opts]
   (assert (some #{kind} bp/kinds) (str "kind is one of " bp/kinds))
   (let [[lo hi] (map #(some-> % sym) (if (vector? addr) addr [addr nil]))]
     (breaks/add-breakpoint! (cond-> (merge (select-keys opts [:value :when]) {:kind kind :addr lo})
                               hi (assoc :end hi))))))

(defn breaks
  "The breakpoints, described."
  []
  (mapv (fn [{:keys [id enabled? hits] :as b}]
          (cond-> {:id id :breakpoint (bp/describe b) :hits hits}
            (not enabled?) (assoc :enabled? false)))
        (breaks/breakpoints)))

(defn unbreak!
  "Remove breakpoint `id`, or with no argument, all of them."
  ([] (breaks/clear-breakpoints!) [])
  ([id] (breaks/remove-breakpoint! id) (breaks)))

(defn why
  "Why the game last stopped at a breakpoint: the hit, described, or nil."
  []
  (when-let [hit (:break @db)]
    (-> hit
        (update :breakpoint #(select-keys % [:id :kind :addr :end :value]))
        (assoc :reason (bp/describe-hit hit)))))

(defn continue!
  "Carry on running after a breakpoint (or a pause)."
  []
  (console/resume!)
  :running)

(defn line!
  "Pause, and run until the PPU starts the next scanline, `n` times
  (default 1). The screen shows the picture drawn so far. Returns where
  the PPU is."
  ([] (line! 1))
  ([n]
   (paused! (fn [e] (dotimes [_ n] (console/step-scanline-on! e))))
   (select-keys (emu/ppu-state (emulator)) [:frame :scanline :dot])))

(defn frame!
  "Pause, and run until the end of the frame, `n` times (default 1).
  Returns the frame number."
  ([] (frame! 1))
  ([n]
   (paused! (fn [e] (dotimes [_ n] (console/run-frame! e))))
   (:frame (emu/ppu-state (emulator)))))

(defn press!
  "Press `button` (:a :b :select :start :up :down :left :right) for
  `:frames` frames (default 4), then let go.

  If paused, runs those frames and stays paused (plus one frame after
  letting go, so the game sees the release). If running, lets go after
  that much time has passed."
  [button & {:keys [frames player] :or {frames 4 player 1}}]
  (let [e (emulator)]
    (emu/button-down! e player button)
    (if (= :running (:status @db))
      (js/setTimeout #(emu/button-up! e player button) (* frames console/frame-ms))
      (paused! (fn [e]
                 (dotimes [_ frames] (console/run-frame! e))
                 (emu/button-up! e player button)
                 (console/run-frame! e))))
    button))

;; ---------------------------------------------------------------------------
;; Printing

(defn dis
  "Print `n` instructions (default 12) disassembled from `addr` (a number
  or a name; default: the program counter). Addresses with names show
  them."
  ([] (dis (:pc (emu/cpu-state (emulator)))))
  ([addr] (dis addr 12))
  ([addr n]
   (let [e (emulator)
         pc (:pc (emu/cpu-state e))
         table (symbol-table)
         name-of (debug-info/namer table)]
     (doseq [{:keys [addr bytes] :as instr} (disasm/disassemble #(emu/cpu-peek e %) (sym addr) n)]
       (when-let [label (debug-info/label-at table addr)]
         (println (str label ":")))
       (println (str (if (= addr pc) "▶ " "  ")
                     (subs (hex addr 4) 1) "  "
                     (.padEnd (str/join " " (map #(if % (subs (hex % 2) 1) "??") bytes)) 9)
                     (disasm/text instr name-of)))))))

(defn hexdump
  "Print `n` bytes (default 128) of CPU memory from `addr`, 16 per line.
  `--` marks I/O addresses that aren't read."
  ([addr] (hexdump addr 128))
  ([addr n]
   (doseq [row (range (quot addr 16) (quot (+ addr n 15) 16))
           :let [base (* 16 row)]]
     (println (str (subs (hex base 4) 1) "  "
                   (str/join " " (for [v (rd base 16)] (if v (subs (hex v 2) 1) "--"))))))))

;; ---------------------------------------------------------------------------
;; Snapshots and lenses

(defn snap
  "The whole machine's state right now, as an immutable value.
  See nes.inspect.snapshot."
  []
  (let [{:keys [header name sha1]} (:rom @db)]
    (snapshot/capture (emulator) (assoc header :name name :sha1 sha1))))

(def diff
  "Bytes that differ between two snapshots. See nes.inspect.snapshot/diff."
  snapshot/diff)

(def search
  "Addresses that changed as `pred` says across snapshots. See nes.inspect.snapshot/search."
  snapshot/search)

(defn print-diff
  "Print the bytes that differ between snapshots `a` and `b` as a table."
  [a b & opts]
  (doseq [{:keys [space addr before after delta]} (apply diff a b opts)]
    (println (str (name space) " " (hex addr 4) ": "
                  (hex before 2) " -> " (hex after 2)
                  "  (" (if (pos? delta) "+" "") delta ")"))))

;; ---------------------------------------------------------------------------
;; Save states

(defn save
  "The whole console right now, as a value `restore!` can go back to. (A
  `snap` is for reading; this is for carrying on from.) It never changes,
  so keep as many as you like. See nes.save-state."
  []
  (console/save-state))

(defn restore!
  "Go back to a state from `save`, in the same game. It carries on from
  there, or stays paused there."
  [state]
  (console/restore-state! state))

(defn what-if
  "What the game would be like after `n` more frames holding `buttons`, as
  a snapshot (for `look`, `diff`...). It's played on a copy of the console,
  so the game on the page doesn't move, and neither do its sounds.

    (diff (snap) (what-if 1))              ; what will the next frame change?
    (look (what-if 60 :right :a))          ; a second of running and jumping"
  [n & buttons]
  (let [e (console/fork)
        {:keys [header name sha1]} (:rom @db)]
    (doseq [b emu/buttons]
      ((if (some #{b} buttons) emu/button-down! emu/button-up!) e 1 b))
    (dotimes [_ n] (emu/frame! e))
    (snapshot/capture e (assoc header :name name :sha1 sha1))))

(defn rom
  "The loaded ROM: its file name, SHA-1 (which lenses are matched by) and
  header."
  []
  (:rom @db))

(defn lenses
  "The names of the lenses for the loaded ROM: its own, then ones for any
  game."
  []
  (mapv :name (lens/lenses-for (rom))))

(defn- find-lens [lens-name]
  (or (some #(when (= lens-name (:name %)) %) (lens/lenses-for (rom)))
      (throw (ex-info (str "No lens called " (pr-str lens-name) " for this ROM. "
                           "There's: " (pr-str (lenses)))
                      {:lens lens-name}))))

(defn register-lens!
  "Add a lens: a map with :rom, :name and :fields (see nes.inspect.lens), or the
  older (register-lens! rom-name fields)."
  ([entry] (lens/register! entry))
  ([rom-name fields] (lens/register! rom-name fields)))

(defn lens!
  "Try out a lens on the loaded game: register `fields` (see nes.inspect.lens) as
  a lens called `lens-name` (default \"REPL\") for this ROM, by its hash,
  and show it in the Lens tab. Run it again with changes to update it."
  ([fields] (lens! "REPL" fields))
  ([lens-name fields] (lens! lens-name nil fields))
  ([lens-name doc fields]
   (let [{:keys [sha1 name]} (or (rom) (throw (ex-info "No ROM loaded yet." {})))]
     (lens/register! (cond-> {:rom (or sha1 name) :name lens-name :fields fields}
                       doc (assoc :doc doc)))
     (swap! db assoc :lens-name lens-name :inspector-tab :lens)
     lens-name)))

(defn current-lens
  "The fields of the lens shown in the Lens tab (or the loaded ROM's
  first lens)."
  []
  (let [ls (lens/lenses-for (rom))]
    (:fields (or (some #(when (= (:lens-name @db) (:name %)) %) ls)
                 (first ls)))))

(defn look
  "The game's state through its lenses: {lens-name values}. With a lens
  name, just that lens's values. Pass a snapshot as the last argument to
  look at that moment instead of the present."
  ([] (look (snap)))
  ([lens-name-or-snapshot]
   (if (string? lens-name-or-snapshot)
     (look lens-name-or-snapshot (snap))
     (into {} (for [{:keys [name fields]} (lens/lenses-for (rom))]
                [name (lens/interpret fields lens-name-or-snapshot)]))))
  ([lens-name s]
   (lens/interpret (:fields (find-lens lens-name)) s)))

(defn lens-source
  "Print lens `lens-name` (default: the one in the Lens tab) as a
  `register!` form, ready to paste into a file under src/main/nes/lenses."
  ([] (lens-source (or (:lens-name @db) (first (lenses)))))
  ([lens-name]
   (println (lens/source (find-lens lens-name) (:sha1 (rom))))))

(defn screen-text
  "The text on screen now, read through text table `table-name` (one
  registered for this game, see nes.inspect.text-table), as a vector of lines.
  With no name, the first table registered for the game."
  ([] (screen-text (:name (first (text-table/tables-for (rom))))))
  ([table-name]
   (let [t (or (some #(when (= table-name (:name %)) (:table %)) (text-table/tables-for (rom)))
               (throw (ex-info (str "No text table called " (pr-str table-name)) {})))
         {:keys [x y]} (:scroll (emu/ppu-state (emulator)))]
     (text-table/visible-lines t #(emu/ppu-peek (emulator) %) x y))))

(defn rom-poke!
  "Change byte `offset` of the cartridge (an offset in the .nes file,
  counting its 16-byte header) in the running game: a live ROM hack."
  [offset value]
  (console/write! [{:space :rom :addr offset :value value}]))

(defn record-code!
  "Start (or with false, stop) recording the code/data log: which ROM bytes
  run as code, which are data, and where subroutines start. See the Code
  tab, and `code-summary`."
  ([] (record-code! true))
  ([on?] (console/log-code! on?) on?))

(defn code-summary
  "What the code/data log has found so far: byte counts, and the `n`
  (default 10) most-called subroutines."
  ([] (code-summary 10))
  ([n]
   (when-let [log (console/code-log)]
     (-> (code-log/summary log)
         (update :routines #(vec (take n %)))))))

(defn tap-snap!
  "Send a snapshot to `tap>` (for Portal or another data browser)."
  []
  (tap> (snap)))

;; ---------------------------------------------------------------------------
;; Loading

(defn load!
  "Load a ROM from a URL the page can fetch, and its names file if it has
  one: (load! \"roms/croom/croom.nes\"), or
  (load! \"roms/cartridj/catch.nes\" \"roms/cartridj/catch.debug.edn\").
  A bare name like \"catch\" means a sample game in roms/cartridj, names
  and all. (Games are made elsewhere: see cartridj, at
  https://github.com/dfornika/nes-gamedev-toolkit-clj.)"
  ([url]
   (if (re-find #"[./]" url)
     (load! url nil)
     (load! (str "roms/cartridj/" url ".nes") (str "roms/cartridj/" url ".debug.edn"))))
  ([url names-url]
   (loading/load-url! url names-url)
   url))

;; ---------------------------------------------------------------------------
;; Tiles

(defn tile
  "Tile `n` (0-255) of pattern table `table` (0 or 1; default 0), as the
  PPU sees it now, as 8 strings of . 1 2 3 (as cartridj.chr
  draws tiles in a game's source)."
  ([n] (tile 0 n))
  ([table n]
   (chr/tile-text (emu/ppu-memory (emulator)) (chr/tile-address table n))))

(defn tile!
  "Redraw tile `n` of pattern table `table` (default 0) from 8 strings of
  . 1 2 3, in the running game. Returns :rom if the change went into the
  cartridge too (so it's in the ROM you download), or :live if only into
  the PPU's memory (games that keep tiles in RAM or switch banks)."
  ([n rows] (tile! 0 n rows))
  ([table n rows]
   (emulator)
   (console/poke-tiles! (chr/text-writes (chr/tile-address table n) rows))))

;; ---------------------------------------------------------------------------
;; Overlays

(defn overlays
  "The overlays the loaded game has, and which are on."
  []
  (let [on (:overlays @db)]
    (mapv (fn [{:keys [name doc]}] {:name name :on? (contains? on name) :doc doc})
          (overlay/overlays-for (:rom @db)))))

(defn overlay!
  "Draw over the game's picture. `fields` is a lens (see nes.inspect.lens) and
  `draw` a function from its values to shapes (see nes.inspect.overlay):

    (overlay! \"Box\" {:x [:u8 0x86] :y [:u8 0xCE]}
              (fn [{:keys [x y]}] [[:rect {:x x :y y :w 16 :h 16 :color :red}]]))

  It's registered for the loaded game and turned on. Call it again with
  the same name to change it; (overlay-off! name) hides it."
  [name fields draw]
  (let [rom (or (:rom @db) (throw (ex-info "No ROM loaded yet." {})))]
    (overlay/register! {:rom (or (:sha1 rom) (:name rom)) :name name :fields fields :draw draw})
    (swap! db update :overlays (fnil conj #{}) name)
    (console/refresh-inspectors!)
    name))

(defn overlay-on!
  "Show the overlay called `name` (see `overlays`)."
  [name]
  (swap! db update :overlays (fnil conj #{}) name)
  (console/refresh-inspectors!)
  name)

(defn overlay-off!
  "Hide the overlay called `name`, or with no argument, all of them."
  ([] (swap! db assoc :overlays #{}) nil)
  ([name] (swap! db update :overlays disj name) nil))
