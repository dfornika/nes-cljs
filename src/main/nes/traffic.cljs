(ns nes.traffic
  "Counting what goes over the CPU's bus on our own console (nes.machine),
  for the Schematic tab's live traffic.

  The CPU uses the bus nearly two million times a second, so what's done for
  each access has to be tiny, and what's done now and then can be slow:

  - Every access adds 1 to a counter, chosen by the top 3 bits of its
    address (`counts`), and leaves a note of itself, packed into one number,
    in a ring of the last `ring-size` (`ring`).
  - The accesses that aren't to memory (the chips' registers, and writes to
    the cartridge's mapper) are much rarer. They're counted by chip, and
    kept in a log (`events`), another ring of packed numbers.
  - `take!`, about ten times a second, turns all that into ClojureScript data.

  Nothing is allocated until `take!`, and nothing here changes what the
  console does. Everything is counted, not sampled. The one thing worked
  out rather than counted is what the PPU reads to draw the picture:
  counting that would mean slowing the PPU down, and which lines it drew
  (`frame!`) says how much it read.

  The data has the same shape as nes.emulator.jsnes-monitor's.")

(def ring-size
  "How many of the most recent accesses to remember (a power of two)."
  64)

(def log-size
  "How many register accesses to remember between `take!`s (a power of two)."
  256)

;; Accesses to memory are counted by the 8 KB of addresses they fall in,
;; reads in slots 0 to 7 and writes in 8 to 15:
;;   0 RAM, 1 PPU registers, 2 sound and controllers, 3 cartridge RAM, 4-7 ROM
;; The rest have slots of their own.
(def ^:private ^:const WRITES 8)
(def ^:private ^:const DMA 16)
(def ^:private ^:const PAD-R 17) (def ^:private ^:const PAD-W 18)
(def ^:private ^:const APU-R 19) (def ^:private ^:const APU-W 20)
(def ^:private ^:const TARGET 20)                 ; + 1 chr, 2 vram, 3 pal
(def ^:private ^:const NMI 24) (def ^:private ^:const FRAMES 25)
(def ^:private ^:const LINES 26)                  ; lines drawn

(def ^:private targets [nil :chr :vram :pal])

(defn create []
  #js {:counts (js/Float64Array. 27)
       :ring (js/Uint32Array. ring-size)
       :n 0
       ;; the log: the access, how many times in a row, and the PPU's line then
       :events (js/Uint32Array. log-size)
       :repeats (js/Uint32Array. log-size)
       :lines (js/Int16Array. log-size)
       :eventN 0
       ;; where the PPUDATA access that's happening goes
       :target 0})

;; An access packed into a number: the address in bits 0-15, the value in
;; 16-23, whether it's a write in 24, and for PPUDATA, its target in 25-26.
(defn- pack [addr v write?]
  (bit-or addr (bit-shift-left v 16) (if ^boolean write? 0x1000000 0)))

(defn- unpack [x]
  {:addr (bit-and x 0xFFFF)
   :value (bit-and (unsigned-bit-shift-right x 16) 0xFF)
   :write? (bit-test x 24)})

(defn- bump! [^js t k n]
  (let [^js c (.-counts t)]
    (aset c k (+ (aget c k) n))))

(defn ppudata!
  "The CPU is about to use PPUDATA, with the PPU's address at `v`: note which
  part of the PPU's memory that is, as using it moves the address on."
  [^js t v]
  (let [a (bit-and v 0x3FFF)]
    (set! (.-target t) (cond (< a 0x2000) 1 (< a 0x3F00) 2 :else 3))))

(defn- log! [^js t x line]
  (let [n (.-eventN t)
        last-i (bit-and (dec n) (dec log-size))]
    (if (and (pos? n) (== x (aget (.-events t) last-i)))
      ;; the same again, as when a loop polls PPUSTATUS
      (aset (.-repeats t) last-i (inc (aget (.-repeats t) last-i)))
      (let [i (bit-and n (dec log-size))]
        (aset (.-events t) i x)
        (aset (.-repeats t) i 1)
        (aset (.-lines t) i line)
        (set! (.-eventN t) (inc n))))))

(defn register?
  "Is an access to `addr` one for the log: to a chip's register, or the mapper?"
  [addr write?]
  (or (and (>= addr 0x2000) (< addr 0x4020))
      (and ^boolean write? (>= addr 0x8000))))

(defn access!
  "The CPU has read or written `v` at `addr`."
  [^js t addr v write?]
  (let [^js c (.-counts t)
        k (bit-or (unsigned-bit-shift-right addr 13) (if ^boolean write? WRITES 0))
        n (.-n t)]
    (aset c k (inc (aget c k)))
    (aset (.-ring t) (bit-and n (dec ring-size)) (pack addr v write?))
    (set! (.-n t) (inc n))))

(defn register!
  "After `access!`, for one that's `register?`. `line`: the PPU's line."
  [^js t addr v write? line]
  (let [ppudata? (and (< addr 0x4000) (== 7 (bit-and addr 7)))
        target (if ppudata? (.-target t) 0)]
    (cond
      ppudata? (bump! t (+ TARGET target) 1)
      (or (< addr 0x4000) (>= addr 0x8000)) nil   ; `access!` counted it
      (== addr 0x4014) (bump! t DMA 256)
      (or (== addr 0x4016) (and (== addr 0x4017) (not write?))) (bump! t (if write? PAD-W PAD-R) 1)
      :else (bump! t (if write? APU-W APU-R) 1))
    (log! t (bit-or (pack addr v write?) (bit-shift-left target 25)) line)))

(defn nmi! "The CPU takes an NMI." [t] (bump! t NMI 1))

(defn frame!
  "A picture is finished. `drawn`: a byte for each line, 1 if it was drawn."
  [^js t drawn]
  (bump! t FRAMES 1)
  (let [n (loop [i 0 n 0] (if (< i 240) (recur (inc i) (+ n (aget drawn i))) n))]
    (bump! t LINES n)))

(defn- latest
  "Which of the `n` entries put in a ring of `size` it still has."
  [n size]
  (range (max 0 (- n size)) n))

(defn take!
  "Everything since the last `take!`, and start counting again:
  `:counts` - counter name -> count, leaving out zeros
  `:events` - the register accesses, oldest first (at most `log-size`);
              PPUDATA ones have a `:target`, :chr :vram or :pal
  `:accesses` - the last accesses of all (at most `ring-size`), oldest first
  `:dropped` - how many more there were than `:accesses` has"
  [^js t]
  (let [^js c (.-counts t)
        at #(aget c %)
        lines (at LINES)
        counts {:ramR (at 0) :ramW (at WRITES)
                :ppuR (at 1) :ppuW (at (+ WRITES 1))
                :cartR (at 3) :cartW (at (+ WRITES 3))
                :prgR (+ (at 4) (at 5) (at 6) (at 7))
                :mapperW (+ (at (+ WRITES 4)) (at (+ WRITES 5)) (at (+ WRITES 6)) (at (+ WRITES 7)))
                :dma (at DMA) :padR (at PAD-R) :padW (at PAD-W) :apuR (at APU-R) :apuW (at APU-W)
                :chr (at (+ TARGET 1)) :vram (at (+ TARGET 2)) :pal (at (+ TARGET 3))
                :nmi (at NMI) :frames (at FRAMES)
                ;; For each line it draws, the PPU reads 34 background tiles
                ;; (a nametable byte, an attribute byte, and 2 bytes of
                ;; pattern), and 2 bytes of pattern for each of 8 sprites
                :vramRender (* lines 34 2)
                :chrRender (* lines (+ (* 34 2) (* 8 2)))}
        events (mapv (fn [k]
                       (let [i (bit-and k (dec log-size))
                             x (aget (.-events t) i)]
                         (assoc (unpack x)
                                :target (nth targets (bit-and (unsigned-bit-shift-right x 25) 3))
                                :repeat (aget (.-repeats t) i)
                                :scanline (aget (.-lines t) i))))
                     (latest (.-eventN t) log-size))
        n (.-n t)
        accesses (mapv #(unpack (aget (.-ring t) (bit-and % (dec ring-size))))
                       (latest n ring-size))
        dropped (- n (count accesses))]
    (.fill c 0)
    (set! (.-n t) 0)
    (set! (.-eventN t) 0)
    {:counts (into {} (filter (fn [[_ v]] (pos? v))) counts)
     :events events :accesses accesses :dropped dropped}))
