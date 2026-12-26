(ns nes.emulator.jsnes-monitor
  "Watching the CPU's bus inside jsnes.

  jsnes has no hooks for observing memory accesses, so while monitoring is
  on we wrap the methods the CPU uses to reach memory (on the live jsnes
  objects, not on the classes) with versions that also count and record
  each access. Turning monitoring off deletes the wrappers, so the
  original methods take over again.

  What we can see:
  - every CPU read and write, classified by which chip answered
    (RAM, PPU registers, sound/IO, controllers, cartridge ROM/RAM, mapper)
  - CPU reads/writes of PPU memory through PPUDATA ($2007)
  - NMI interrupts and sprite DMA

  What we can't see: jsnes draws the picture without going through its PPU
  memory-access code, so the PPU's own fetches of tiles and nametables
  while drawing are ESTIMATED from whether rendering was switched on.

  Watching every access is expensive: the CPU makes nearly two million a
  second. So the common, dull ones (RAM, and cartridge ROM and RAM) are
  only watched in one frame out of every `watch-every`, and their counts
  scaled up to match. I/O register accesses, which are rare and are what
  the bus log lists, are watched in every frame. A single instruction
  stepped while paused is always watched in full (`watch-fully!`).

  The same wrappers also serve read/write breakpoints (`state.watch`) and
  tell the code/data log (`state.codeLog`) when an NMI starts."
  (:require [nes.emulator.jsnes-code-log :as code-log]))

(def ring-size
  "How many of the most recent bus accesses to remember (a power of two)."
  64)

(def ^:private max-events 400)

(def ^:private watch-every
  "Watch RAM and cartridge accesses in one frame out of this many."
  4)

(def ^:private counter-names
  "The counters, in the order they are kept in the monitor's `counts` array.
  Numbered slots in a typed array are much cheaper to bump, a million or so
  times a second, than properties looked up by name."
  ["ramR" "ramW" "ppuR" "ppuW" "dma" "padR" "padW" "apuR" "apuW"
   "cartR" "cartW" "mapperW" "prgR" "chr" "vram" "pal" "nmi" "frames"
   "vramRender" "chrRender"])

(def ^:private ^:const RAM-R 0) (def ^:private ^:const RAM-W 1)
(def ^:private ^:const PPU-R 2) (def ^:private ^:const PPU-W 3)
(def ^:private ^:const DMA 4)
(def ^:private ^:const PAD-R 5) (def ^:private ^:const PAD-W 6)
(def ^:private ^:const APU-R 7) (def ^:private ^:const APU-W 8)
(def ^:private ^:const CART-R 9) (def ^:private ^:const CART-W 10)
(def ^:private ^:const MAPPER-W 11) (def ^:private ^:const PRG-R 12)
(def ^:private ^:const CHR 13) (def ^:private ^:const VRAM 14) (def ^:private ^:const PAL 15)
(def ^:private ^:const NMI 16) (def ^:private ^:const FRAMES 17)
(def ^:private ^:const VRAM-RENDER 18) (def ^:private ^:const CHR-RENDER 19)
;; not reported: how many of the frames had RAM and cartridge accesses watched
(def ^:private ^:const WATCHED 20)

(defn create
  "A fresh monitor: counters, an event log, and a ring of recent accesses."
  []
  #js {:counts (js/Float64Array. (inc (count counter-names)))
       :quiet false                     ; skipping RAM and cartridge accesses?
       :frameNo 0
       :events #js []
       :accA (js/Uint16Array. ring-size)
       :accV (js/Uint8Array. ring-size)
       :accW (js/Uint8Array. ring-size)
       :accN 0
       :accTaken 0})

(defn- bump! [^js m k n]
  (let [^js c (.-counts m)]
    (aset c k (+ (aget c k) n))))

(defn- remember! [^js m addr v write?]
  (let [i (bit-and (.-accN m) (dec ring-size))]
    (aset (.-accA m) i addr)
    (aset (.-accV m) i v)
    (aset (.-accW m) i (if write? 1 0))
    (set! (.-accN m) (inc (.-accN m)))))

(defn- log-event!
  "Log an I/O access. `target` is where in PPU memory a PPUDATA access
  went (\"chr\", \"vram\" or \"pal\"), else nil."
  [^js m ^js ppu addr v write? target]
  (let [^js events (.-events m)
        ^js last-event (when (pos? (.-length events)) (aget events (dec (.-length events))))]
    (if (and last-event
             (== addr (.-addr last-event))
             (identical? write? (.-write last-event))
             (== v (.-value last-event))
             (identical? target (.-target last-event)))
      ;; The same access again (like a loop polling PPUSTATUS): count it
      ;; instead of logging it again.
      (set! (.-repeat last-event) (inc (.-repeat last-event)))
      (do
        (.push events #js {:addr addr :value v :write write? :repeat 1
                           :scanline (.-scanline ppu) :target target})
        (when (> (.-length events) max-events) (.shift events))))))

(defn- ram-access! [^js m addr v write?]
  (when-not ^boolean (.-quiet m)
    (bump! m (if write? RAM-W RAM-R) 1)
    (remember! m addr v write?)))

(defn watch-fully!
  "Watch every access from now until the end of the frame (for stepping
  one instruction at a time)."
  [^js m]
  (set! (.-quiet m) false))

(defn- ppudata-target
  "Which part of PPU memory a PPUDATA ($2007) access is about to touch."
  [^js ppu]
  (let [a (bit-and (.-vramAddress ppu) 0x3FFF)]
    (cond (< a 0x2000) "chr"
          (< a 0x3F00) "vram"
          :else "pal")))

(defn- target-counter [target]
  (case target "chr" CHR "vram" VRAM PAL))

(defn- bus-access!
  "Count and record an access that went through the cartridge connector
  or to an I/O register (anything at $2000 and up). `target`: see
  `log-event!`."
  [^js m ^js ppu addr v write? target]
  (remember! m addr v write?)
  (cond
    (< addr 0x2000) (bump! m (if write? RAM-W RAM-R) 1)
    (< addr 0x4000) (do (bump! m (if write? PPU-W PPU-R) 1)
                        (log-event! m ppu addr v write? target))
    (== addr 0x4014) (do (bump! m DMA 256)
                         (log-event! m ppu addr v write? target))
    (or (== addr 0x4016) (and (== addr 0x4017) (not write?)))
    (do (bump! m (if write? PAD-W PAD-R) 1)
        (log-event! m ppu addr v write? target))
    (< addr 0x4020) (do (bump! m (if write? APU-W APU-R) 1)
                        (log-event! m ppu addr v write? target))
    (< addr 0x6000) nil
    (< addr 0x8000) (bump! m (if write? CART-W CART-R) 1)
    write? (do (bump! m MAPPER-W 1)
               (log-event! m ppu addr v write? target))
    :else (bump! m PRG-R 1)))

(defn- ppudata? [addr]
  (and (<= 0x2000 addr 0x3FFF) (== 7 (bit-and addr 7))))

(defn install!
  "Wrap `nes`'s (a jsnes NES) memory-access methods so that every access
  is reported to whichever of these `state` (a JS object) holds:

  - `state.monitor`: a monitor from `create`, which counts and records
    accesses
  - `state.watch`: a function (watch addr value write?), called for every
    CPU read and write (used for read/write breakpoints)

  Either can be added or removed later without reinstalling. Call this
  again after jsnes replaces its CPU or mapper (on reset and ROM load)."
  [^js nes ^js state]
  (let [^js cpu (.-cpu nes)
        ^js ppu (.-ppu nes)
        ^js mmap (.-mmap nes)
        proto (.getPrototypeOf js/Object cpu)
        orig (fn [k] (aget proto k))
        load (orig "load")
        load-direct (orig "loadDirect")
        load16 (orig "load16bit")
        write (orig "write")
        push (orig "push")
        pull (orig "pull")
        nmi (orig "doNonMaskableInterrupt")
        ram! (fn [addr v write?]
               (when-let [m (.-monitor state)]
                 (when (< addr 0x2000) (ram-access! m addr v write?))))
;; jsnes fetches opcodes without these methods, so a read that comes
        ;; through them is something else, even one of the next opcode: the
        ;; code/data log needs to know (see nes.emulator.jsnes-code-log)
        loading (fn [method addr]
                  (if-let [^js l (.-codeLog state)]
                    (do (set! (.-loading l) true)
                        (let [v (.call method cpu addr)]
                          (set! (.-loading l) false)
                          v))
                    (.call method cpu addr)))
        watch! (fn [addr v write?]
                 (when-let [f (.-watch state)] (f addr v write?)))]
    ;; Every CPU access goes through these. (RAM accesses are counted here;
    ;; the monitor counts everything else in the mapper's methods, below.)
    (set! (.-load cpu)
          (fn [addr]
            (let [v (loading load addr)]
              (ram! addr v false)
              (watch! addr v false)
              v)))
    (set! (.-loadDirect cpu)
          (fn [addr]
            (let [v (loading load-direct addr)]
              (ram! addr v false)
              (watch! addr v false)
              v)))
    (set! (.-load16bit cpu)
          (fn [addr]
            (let [v (loading load16 addr)
                  lo (bit-and v 0xFF)
                  hi (bit-shift-right v 8)]
              (when (< addr 0x1FFF)
                (ram! addr lo false)
                (ram! (inc addr) hi false))
              (watch! addr lo false)
              (watch! (bit-and (inc addr) 0xFFFF) hi false)
              v)))
    (set! (.-write cpu)
          (fn [addr v]
            (ram! addr v true)
            (.call write cpu addr v)
            (watch! addr v true)))
    (set! (.-push cpu)
          (fn [v]
            (let [addr (bit-or 0x100 (bit-and (.-REG_SP cpu) 0xFF))]
              (ram! addr v true)
              (.call push cpu v)
              (watch! addr v true))))
    (set! (.-pull cpu)
          (fn []
            (let [v (.call pull cpu)
                  addr (bit-or 0x100 (bit-and (.-REG_SP cpu) 0xFF))]
              (ram! addr v false)
              (watch! addr v false)
              v)))
    (set! (.-doNonMaskableInterrupt cpu)
          (fn [status]
            (when-let [m (.-monitor state)] (bump! m NMI 1))
            (when-let [l (.-codeLog state)] (code-log/nmi! l))
            (.call nmi cpu status)))
    (when mmap
      (let [mproto (.getPrototypeOf js/Object mmap)
            mload (aget mproto "load")
            mwrite (aget mproto "write")]
        (set! (.-load mmap)
              (fn [addr]
                (if-let [m (when-let [^js m (.-monitor state)]
                             (when-not (and ^boolean (.-quiet m) (>= addr 0x6000)) m))]
                  (let [target (when (ppudata? addr) (ppudata-target ppu))
                        v (.call mload mmap addr)]
                    (when target (bump! m (target-counter target) 1))
                    (bus-access! m ppu addr v false target)
                    v)
                  (.call mload mmap addr))))
        (set! (.-write mmap)
              (fn [addr v]
                (when-let [m (when-let [^js m (.-monitor state)]
                               (when-not (and ^boolean (.-quiet m) (<= 0x6000 addr 0x7FFF)) m))]
                  (let [target (when (ppudata? addr) (ppudata-target ppu))]
                    (when target (bump! m (target-counter target) 1))
                    (bus-access! m ppu addr v true target)))
                (.call mwrite mmap addr v)))))))

(defn uninstall!
  "Remove the wrappers so jsnes's own methods take over."
  [^js nes]
  (let [^js cpu (.-cpu nes)
        ^js mmap (.-mmap nes)]
    (doseq [k ["load" "loadDirect" "load16bit" "write" "push" "pull" "doNonMaskableInterrupt"]]
      (js-delete cpu k))
    (when mmap
      (js-delete mmap "load")
      (js-delete mmap "write"))))

(defn frame-done!
  "Called at the end of each frame: estimate the PPU's own memory fetches
  for the frame, from whether the background and sprites were switched on.
  Per visible line the PPU fetches, for each of 34 background tiles, a
  nametable byte, an attribute byte and two pattern bytes; and for 8
  sprites, two pattern bytes each."
  [^js m ^js ppu]
  (bump! m FRAMES 1)
  (when-not ^boolean (.-quiet m) (bump! m WATCHED 1))
  (let [n (inc (.-frameNo m))]
    (set! (.-frameNo m) n)
    (set! (.-quiet m) (not (zero? (mod n watch-every)))))
  (when (== 1 (.-f_bgVisibility ppu))
    (bump! m VRAM-RENDER (* 240 34 2))
    (bump! m CHR-RENDER (* 240 34 2)))
  (when (== 1 (.-f_spVisibility ppu))
    (bump! m CHR-RENDER (* 240 8 2))))

(defn- jsnes-scanline->scanline [s]
  (if (= s 20) -1 (mod (+ s 241) 262)))

(defn take!
  "Everything recorded since the last call, as ClojureScript data, and
  reset the counters:
  `:counts` - map of counter name (keyword) to count
  `:events` - I/O register accesses, oldest first; PPUDATA ones have a
               `:target`, :chr :vram or :pal
  `:accesses` - the most recent bus accesses (at most `ring-size`), oldest first
  `:dropped` - how many more accesses happened than `:accesses` holds"
  [^js m]
  (let [^js c (.-counts m)
        frames (aget c FRAMES)
        watched (aget c WATCHED)
        ;; scale the counts only watched in some frames up to all of them
        scale (if (and (pos? watched) (> frames watched)) (/ frames watched) 1)
        _ (doseq [i [RAM-R RAM-W CART-R CART-W PRG-R]]
            (aset c i (* scale (aget c i))))
        counts (into {} (for [[i k] (map-indexed vector counter-names)
                              :when (pos? (aget c i))]
                          [(keyword k) (aget c i)]))
        events (vec (for [^js e (.-events m)]
                      {:addr (.-addr e) :value (.-value e) :write? (.-write e)
                       :repeat (.-repeat e)
                       :target (some-> (.-target e) keyword)
                       :scanline (jsnes-scanline->scanline (.-scanline e))}))
        n (.-accN m)
        new-count (- n (.-accTaken m))
        kept (min new-count ring-size)
        accesses (vec (for [k (range (- n kept) n)
                            :let [i (mod k ring-size)]]
                        {:addr (aget (.-accA m) i)
                         :value (aget (.-accV m) i)
                         :write? (= 1 (aget (.-accW m) i))}))]
    (.fill c 0)
    (set! (.-events m) #js [])
    (set! (.-accTaken m) n)
    {:counts counts :events events :accesses accesses
     :dropped (- new-count kept)}))
