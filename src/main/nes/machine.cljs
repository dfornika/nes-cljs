(ns nes.machine
  "A whole NES, in ClojureScript: our 6502 (nes.cpu.core), our PPU
  (nes.ppu.core), our sound chip (nes.apu.core), 2 KB of RAM, two
  controllers and a cartridge (nes.cartridge), wired together the way the
  console's circuit board wires them.

  ## The bus

  The CPU reaches everything through addresses:

    $0000-$1FFF  2 KB of RAM, four times over
    $2000-$3FFF  the PPU's 8 registers, over and over
    $4014        sprite DMA: write a page number, and the 256 bytes there
                 are copied into the PPU's sprite memory, a byte every 2
                 cycles (513 or 514 cycles, with the CPU paused)
    $4016 $4017  the controllers (writing $4017 is the sound chip)
    $4000-$4017  the rest: the sound chip
    $4020-$FFFF  the cartridge

  ## Keeping time

  The PPU runs 3 dots for every CPU cycle. Each time the CPU uses the bus
  (nes.cpu.core makes every read and write a real 6502 makes, dummy ones
  included), the access happens, then the PPU runs its 3 dots and the sound
  chip its cycle. Cycles in an instruction that don't use the bus are made
  up at its end. (jsnes does the same.)

  ## The PPU runs late

  That's what it looks like from the CPU, and what has to come out right.
  But most of the time the CPU isn't looking, so the PPU isn't really run
  every cycle: the console counts the dots it owes (`owed`), and it runs
  them together, which is much faster (nes.ppu.core/run-dots!), just before
  anything that could tell the difference (`catch-up!`):

  - the CPU reading or writing one of its registers, or sprite DMA;
  - a write to the cartridge, which may switch the tiles the PPU sees;
  - the start and end of vertical blank, which the CPU may hear about by NMI,
    so they have to happen in the right cycle (`quiet` counts the dots
    until then);
  - the end of `step!` or `frame!`, as anyone might look after that.

  A cartridge can interrupt too, by counting the PPU's lines (the MMC3). It
  says how long it surely won't (nes.cartridge/quiet-dots), and `quiet`
  is no more than that.

  ## DMA

  Two things can take the bus from the CPU: sprite DMA ($4014), and the
  sound chip fetching a byte of a sample, which takes 3 or 4 cycles. The
  CPU can only be held on a read, so a fetch waits for the next one; and
  a held CPU repeats that read every cycle, which a register with side
  effects notices. See `dma-cycle!`.

  ## NMI

  The PPU asks for an NMI at the start of vertical blank (when PPUCTRL bit
  7 is on). The CPU notices the request rise, checking every cycle, and
  takes the interrupt between instructions: after this one if the rise came
  before its last cycle, after the next one if not. That's the 6502's rule;
  the exact edge cases are for the test ROMs (docs/ppu_plan.md, step 6).

  ## IRQ

  Some cartridges (the MMC3) and the sound chip can interrupt the CPU too,
  by holding its IRQ line down. The CPU looks at the line near the end of
  each instruction (as its second-to-last cycle ends),
  and takes the interrupt after it unless the I flag is set. CLI, SEI and
  PLP change I too late for that look, so an IRQ that's waiting comes one
  instruction after a CLI, and still comes after an SEI; RTI restores I in
  time. (A taken branch that stays in its page looks a cycle earlier than
  other instructions do.)

  ## Watching the bus

  Two things may want to see every access: breakpoints on reads and writes,
  and the count of the traffic (nes.traffic). Each access asks one question,
  is anyone watching (`watched`)?, so it costs next to nothing when no one is.

  The code/data log (nes.code-recorder) wants to know what a read was for, as
  well as where. Only the bus the CPU sees knows that, so `bus-for` tells it.

  A machine is a map of its parts, plus `:s`, a JS object of the numbers
  that change every cycle."
  (:require [nes.apu.core :as apu]
            [nes.breakpoints :as bp]
            [nes.bytes :as bytes]
            [nes.cartridge :as cart]
            [nes.code-recorder :as recorder]
            [nes.cpu.core :as cpu]
            [nes.cpu.registers :refer [reg]]
            [nes.ppu.core :as ppu]
            [nes.ppu.registers :as r]
            [nes.ppu.render :as render]
            [nes.traffic :as traffic]))

;; A record, so its parts are quick to get at: the functions that run
;; every cycle read its fields directly, (.-ppu m), rather than through a
;; keyword lookup, which costs more than it looks (measured, 2026-12-13).
(defrecord Machine [cpu ppu apu ram cart s bus])

(def rgb
  "What each of the 64 color numbers looks like, as [red green blue], 0
  to 255 each. The NES made its colors as a TV signal, not as red, green
  and blue, so every emulator's table is someone's measurement and they
  all differ a little; this is the one jsnes draws with."
  [[82 82 82] [0 0 180] [0 0 160] [61 0 177] [105 0 116] [91 0 0] [95 0 0] [64 24 0]
   [16 47 0] [8 74 8] [0 103 0] [0 66 18] [0 40 109] [0 0 0] [0 0 0] [0 0 0]
   [231 213 196] [0 64 255] [34 14 220] [107 71 255] [159 0 215] [215 10 104] [188 25 0] [177 84 0]
   [91 106 0] [3 140 0] [0 171 0] [0 136 44] [0 114 164] [0 0 0] [0 0 0] [0 0 0]
   [248 248 248] [60 171 255] [129 121 255] [197 91 255] [242 72 255] [255 73 223] [255 109 71] [247 180 0]
   [255 224 0] [117 227 0] [43 244 3] [46 184 120] [24 226 229] [120 120 120] [0 0 0] [0 0 0]
   [255 255 255] [190 242 255] [184 184 248] [216 184 248] [255 182 255] [255 195 255] [255 209 199] [255 218 154]
   [248 237 136] [221 255 131] [184 248 184] [172 248 245] [176 255 255] [248 216 248] [0 0 0] [0 0 0]])

(def master-palette
  "The 64 colors, as 32-bit 0x00BBGGRR numbers (the same as jsnes's)."
  (js/Uint32Array.from
   (clj->js (for [[red green blue] rgb]
              (bit-or (bit-shift-left blue 16) (bit-shift-left green 8) red)))))

;; ---------------------------------------------------------------------------
;; Time passing, and NMI
;;
;; `bus` counts the CPU cycles so far in this instruction. The NMI input
;; is watched as the PPU runs: when the PPU's request rises, `raised` is set,
;; with the cycle it rose in and how many dots of that cycle's 3 were left.
;; At the end of the instruction, if at least 5 dots were left after the
;; rise, the NMI is taken before the next instruction; if not, after it.
;; (jsnes's rule: the CPU looks at its NMI input once, near the end of each
;; instruction, and a rise needs a moment to get there.)

(defn- nmi-check!
  "The PPU's NMI request may have changed: watch for it rising (and for it
  falling again too soon to count). `dots-left` is the dots left in this
  advance of the PPU after the change, or nil if a register access caused it."
  [^Machine m ^js s dots-left]
  (let [level (r/nmi? (.-ppu m))]
    (cond
      (and level (not (.-nmiLevel s)))
      (do (set! (.-raised s) true)
          (set! (.-raisedAt s) (.-bus s))
          (when dots-left (set! (.-dotsLeft s) dots-left)))
      ;; Falling again as vertical blank ends, just after NMI was turned on.
      ;; If the request was up for 2 PPU dots or more, the CPU saw it, and
      ;; the NMI happens (blargg's ppu_vbl_nmi 07). The turning on happened
      ;; before this cycle's dots, and `dots-left` of them are still to come.
      (and (not level) (.-nmiLevel s) (.-raised s) dots-left)
      (if (and (= (.-bus s) (.-raisedAt s)) (>= dots-left 2))
        (set! (.-raised s) false)
        (do (set! (.-nmiPending s) true)
            (set! (.-raised s) false)))

      ;; Reading PPUSTATUS (or turning NMI off) on the PPU clock vertical
      ;; blank starts, or the one after: too soon for the CPU to see it, so
      ;; there's no NMI (blargg's ppu_vbl_nmi 06 and 08, vbl_nmi_timing 5 and 6)
      (and (not level) (.-nmiLevel s) (.-raised s))
      (let [diff (- (.-bus s) (.-raisedAt s))
            ;; PPU dots since the rise: the rest of its cycle, then whole cycles
            since (+ (.-dotsLeft s) (* 3 (dec diff)))]
        (when (or (zero? diff) (<= since 1))
          (set! (.-raised s) false))))
    (set! (.-nmiLevel s) level)))

(defn- reckon-quiet!
  "Work out how long the PPU can be left alone."
  [^Machine m ^js s]
  (let [ppu (.-ppu m)
        dots (ppu/quiet-dots ppu)]
    (set! (.-quiet s)
          ;; a cartridge has nothing to count while the PPU isn't fetching
          (if (and ^boolean (.-irqCart s) (ppu/drawing-now? ppu))
            (min dots (cart/quiet-dots (.-cart m)))
            dots))))

(defn- catch-up!
  "Have the PPU run the dots it owes (see 'The PPU runs late' in the
  namespace docstring)."
  [^Machine m ^js s]
  (let [owed (.-owed s)]
    (when (pos? owed)
      (let [^js ppu (.-ppu m), cart (.-cart m)
            quietly (min owed (.-quiet s))
            n (- owed quietly)]
        (set! (.-owed s) 0)
        (when (pos? quietly)
          (ppu/run-dots! ppu cart quietly)
          (set! (.-quiet s) (- (.-quiet s) quietly)))
        (when (pos? n)
          (dotimes [i n]
            ;; The NMI request (vertical blank, and NMI on) can only change as
            ;; vertical blank starts or ends, so it's checked then. (Register
            ;; writes that change it are checked in `read!` and `write!`.)
            (when-let [event (ppu/tick! ppu cart)]
              (if (keyword-identical? event :vblank)
                (do (set! (.-frameDone s) true)
                    (when-some [t (.-traffic s)] (traffic/frame! t (.-drawn ppu)))
                    (when-some [r (.-recorder s)] (recorder/frame! r))
                    (set! (.-frames s) (inc (.-frames s))))
                ;; the pre-render line: where the next picture will start, for the views
                (let [{:keys [x y]} (r/scroll-position (r/reg ppu r/T) (r/reg ppu r/X))]
                  (set! (.-scrollX s) x)
                  (set! (.-scrollY s) y)))
              (nmi-check! m s (- n i 1))))
          (reckon-quiet! m s))))))

(defn- touched!
  "The CPU has just used one of the PPU's registers, or written to the
  cartridge: a cartridge that interrupts may do it sooner now."
  [m ^js s]
  (when ^boolean (.-irqCart s) (reckon-quiet! m s)))

(defn- cycle!
  "The rest of a CPU cycle, after its access: 3 dots of the PPU, and a
  cycle of the sound chip. `irqs` remembers whether the sound chip was
  asking for an interrupt as each of the last few cycles ended, the latest
  in bit 0."
  [^Machine m ^js s]
  (let [owed (+ (.-owed s) 3)]
    (set! (.-owed s) owed)
    (when (> owed (.-quiet s)) (catch-up! m s)))
  (let [apu (.-apu m)]
    (set! (.-irqs s) (bit-or (bit-and (bit-shift-left (.-irqs s) 1) 7)
                             (if ^boolean (apu/irq? apu) 1 0)))
    ;; What this does, the CPU can first see in its next cycle
    (when ^boolean (apu/tick! apu)
      (when-some [sink (.-sink s)]
        (let [v (apu/sample apu)] (sink v v))))))

;; ---------------------------------------------------------------------------
;; Controllers
;;
;; Writing 1 then 0 to $4016 makes both controllers take a snapshot of
;; their buttons; then each read of $4016 (or $4017, for the second) gives
;; the next button in bit 0: A, B, Select, Start, Up, Down, Left, Right.

(def ^:private button-bits
  {:a 0 :b 1 :select 2 :start 3 :up 4 :down 5 :left 6 :right 7})

(defn button!
  "Press (`down?` true) or let go of `button` on controller `player` (1 or 2)."
  [{:keys [^js s]} player button down?]
  (when-let [b (button-bits button)]
    (let [k (if (= player 2) "held2" "held1")
          held (aget s k)]
      (aset s k (if down? (bit-or held (bit-shift-left 1 b)) (bit-and held (bit-not (bit-shift-left 1 b))))))))

(defn- strobe! [^js s value]
  (when (or (bit-test value 0) (pos? (.-strobe s)))
    (set! (.-shift1 s) (.-held1 s))
    (set! (.-shift2 s) (.-held2 s)))
  (set! (.-strobe s) (bit-and value 1)))

(defn- read-pad! [^js s player]
  (let [k (if (= player 2) "shift2" "shift1")
        held (if (= player 2) (.-held2 s) (.-held1 s))]
    ;; the top bits are whatever was last on the bus: usually $40
    (bit-or 0x40
            (if (pos? (.-strobe s))
              (bit-and held 1)
              (let [sh (aget s k)]
                (aset s k (bit-or (bit-shift-right sh 1) 0x80))   ; after 8 reads: 1s
                (bit-and sh 1))))))

;; ---------------------------------------------------------------------------
;; Watching the bus (see the namespace docstring)

(defn- watch!
  "Stop if there's a breakpoint on this access."
  [^js s addr value write?]
  (when-let [flags (.-bpFlags s)]
    (when (and (pos? (bit-and (bytes/at flags (bp/normalize addr)) (if write? bp/flag-write bp/flag-read)))
               (nil? (.-hit s)))
      (let [hit {:kind (if write? :write :read) :addr addr :value value :pc (.-instrPc s)}]
        (when-let [b (bp/matching (.-bps s) hit)]
          (set! (.-hit s) (assoc hit :breakpoint b)))))))

(defn- line-now
  "The line the PPU is on, counting the dots it owes. -1 is the pre-render line."
  [^Machine m ^js s]
  (let [ppu (.-ppu m)
        line (mod (+ (ppu/line ppu) (quot (+ (ppu/dot ppu) (.-owed s)) 341)) 262)]
    (if (== line 261) -1 line)))

(defn- seen!
  "The CPU has read or written `value` at `addr`, and someone's watching."
  [^Machine m ^js s addr value write?]
  (when-some [t (.-traffic s)]
    (traffic/access! t addr value write?)
    (when ^boolean (traffic/register? addr write?)
      (traffic/register! t addr value write? (line-now m s))))
  (watch! s addr value write?))

(defn- ppudata-next!
  "The CPU is about to use the PPU register at `addr`: if that's PPUDATA, and
  the traffic's being counted, note where in the PPU's memory it's going."
  [^Machine m ^js s addr]
  (when-some [t (.-traffic s)]
    (when (== 7 (bit-and addr 7))
      (traffic/ppudata! t (r/reg (.-ppu m) r/V)))))

(defn- reckon-watched!
  "Work out whether anyone's watching the bus."
  [^js s]
  (set! (.-watched s) (or (some? (.-bpFlags s)) (some? (.-traffic s)))))

;; ---------------------------------------------------------------------------
;; The bus

(defn peek-cpu
  "The byte at CPU address `addr`, without side effects, or nil where
  reading has them (the PPU's registers, the controllers)."
  [{:keys [ram cart]} addr]
  (cond
    (< addr 0x2000) (bytes/at ram (bit-and addr 0x7FF))
    (< addr 0x4020) nil
    :else (cart/cpu-read cart addr)))

(defn- access!
  "What reading CPU address `addr` gives, and does. (RAM and the cartridge
  come first, as they're nearly every read.)"
  [^Machine m ^js s addr]
  (let [^not-native cart (.-cart m)]
    (cond
      (< addr 0x2000) (bytes/at (.-ram m) (bit-and addr 0x7FF))
      (>= addr 0x4020) (let [v (cart/cpu-read cart addr)]
                         (if (nil? v) (.-dataBus s) v))
      (< addr 0x4000) (let [_ (catch-up! m s)
                            _ (ppudata-next! m s addr)
                            v (ppu/cpu-read! (.-ppu m) cart addr)]
                        (nmi-check! m s nil)
                        (touched! m s)
                        v)
      (== addr 0x4016) (read-pad! s 1)
      (== addr 0x4017) (read-pad! s 2)
      ;; bit 5 isn't connected to anything: it's what was on the bus
      (== addr 0x4015) (bit-or (apu/read-status! (.-apu m)) (bit-and (.-dataBus s) 0x20))
      :else (.-dataBus s))))

(declare hold!)

(defn- read! [^Machine m ^js s addr]
  (when ^boolean (apu/dma-wanted? (.-apu m)) (hold! m s addr))
  (set! (.-bus s) (inc (.-bus s)))
  (let [v (access! m s addr)]
    ;; $4015 is inside the CPU's chip: reading it doesn't touch the bus outside
    (when-not (== addr 0x4015) (set! (.-dataBus s) v))
    (cycle! m s)
    (when ^boolean (.-watched s) (seen! m s addr v false))
    v))

(defn- dma!
  "Start copying page `page` ($xx00-$xxFF) into the PPU's sprite memory.
  The copy itself happens in `dma-cycle!`, one CPU cycle at a time, while
  the CPU is held: 513 cycles (514 if it started on an even cycle)."
  [^js s page]
  (set! (.-dmaPage s) page)
  (set! (.-dmaLeft s) 256)
  (set! (.-dmaHalt s) true)
  (set! (.-dmaFull s) false))

(defn- held-read!
  "The CPU is held while trying to read `addr`: it tries again every cycle,
  side effects and all. (A controller only notices the first of a run of
  reads.)"
  [m ^js s addr]
  (when (and (>= addr 0)
             (not (and (or (== addr 0x4016) (== addr 0x4017)) (pos? (.-dmcWait s)))))
    (access! m s addr)))

(defn- dma-cycle!
  "One CPU cycle of DMA, with the CPU held. `addr` is the address it was
  about to read, or -1 if that can't matter.

  The chip that does DMA (inside the CPU) takes turns: it reads on odd
  cycles and writes on even ones. Each kind of DMA first spends a cycle
  stopping the CPU, and waits another if it isn't the right turn.

  - Sprite DMA: a read of the next byte of the page, then a write of that
    byte to the PPU's sprite memory. 256 of each. Reading goes through the
    bus, which matters for a page in $2000-$3FFF: then each read is a read
    of a PPU register, side effects and all ($2007 moves on, $2002 clears
    vertical blank). (The write goes to OAMDATA ($2004) on a real NES. Here
    it goes straight into sprite memory where OAMADDR points, and OAMADDR
    goes up by 1, as a $2004 write outside drawing does.)
  - The sound chip's: one more cycle of waiting, then it reads a byte of
    its sample. If both want to read, this one goes first, and sprite DMA
    loses a turn."
  [^Machine m ^js s addr]
  (let [apu (.-apu m)
        read-turn? (not (apu/on-even-cycle? apu))
        dmc? (apu/dma-wanted? apu)]
    (set! (.-bus s) (inc (.-bus s)))
    (cond
      (and read-turn? dmc? (>= (.-dmcWait s) 2))
      (let [v (or (cart/cpu-read (.-cart m) (apu/dma-address apu)) (.-dataBus s))]
        (when-some [r (.-recorder s)] (recorder/fetched! r (.-cart m) (apu/dma-address apu) true))
        (set! (.-dataBus s) v)
        (set! (.-dmcWait s) -1)
        (apu/dma-done! apu v))

      (.-dmaHalt s)
      (set! (.-dmaHalt s) false)

      (and read-turn? (pos? (.-dmaLeft s)))
      (let [from (+ (* 256 (.-dmaPage s)) (- 256 (.-dmaLeft s)))
            v (access! m s from)]
        (set! (.-dataBus s) v)
        (set! (.-dmaByte s) v)
        (set! (.-dmaFull s) true)
        (when-some [r (.-recorder s)] (recorder/fetched! r (.-cart m) from false))
        (watch! s from v false))

      (and (not read-turn?) (.-dmaFull s))
      (let [ppu (.-ppu m)
            _ (catch-up! m s)
            to (r/reg ppu r/OAM-ADDR)]
        (bytes/put! (:oam ppu) to (.-dmaByte s))
        (r/set-reg! ppu r/OAM-ADDR (bit-and (inc to) 0xFF))
        (set! (.-dmaFull s) false)
        (set! (.-dmaLeft s) (dec (.-dmaLeft s))))

      :else (held-read! m s addr))
    (when dmc? (set! (.-dmcWait s) (inc (.-dmcWait s))))
    (cycle! m s)))

(defn- hold!
  "The sound chip wants a byte, and the CPU is about to read `addr`: hold
  the CPU until it has it."
  [^Machine m ^js s addr]
  (let [from (.-bus s)]
    (loop []
      (when ^boolean (apu/dma-wanted? (.-apu m))
        (dma-cycle! m s addr)
        (recur)))
    (set! (.-dmcWait s) 0)
    (set! (.-stolen s) (+ (.-stolen s) (- (.-bus s) from)))))

(defn- write! [^Machine m ^js s addr v]
  (set! (.-bus s) (inc (.-bus s)))
  (set! (.-dataBus s) v)
  (cond
    (< addr 0x2000) (bytes/put! (.-ram m) (bit-and addr 0x7FF) v)
    (< addr 0x4000) (do (catch-up! m s)
                        (ppudata-next! m s addr)
                        (ppu/cpu-write! (.-ppu m) (.-cart m) addr v)
                        (nmi-check! m s nil)
                        (touched! m s))
    (== addr 0x4014) (dma! s v)
    (== addr 0x4016) (strobe! s v)
    (< addr 0x4018) (apu/write! (.-apu m) addr v)
    (< addr 0x4020) nil
    :else (do (catch-up! m s)
              (cart/cpu-write! (.-cart m) addr v)
              (touched! m s)))
  (cycle! m s)
  (when ^boolean (.-watched s) (seen! m s addr v true)))

(defn- bus-for
  "The bus nes.cpu.core runs on (see its namespace docstring)."
  [m ^js s]
  (let [cart (:cart m)]
    (reify cpu/Bus
      (fetch [_ a]
        (let [op (read! m s a)]
          (when-some [r (.-recorder s)] (recorder/ran! r cart a op))
          op))
      (read-operand [_ a] (read! m s a))
      (read [_ a]
        (let [v (read! m s a)]
          (when-some [r (.-recorder s)] (recorder/data! r cart a))
          v))
      (dummy-read [_ a] (read! m s a))
      (read16 [_ a] (let [lo (read! m s a)] (bit-or lo (bit-shift-left (read! m s (bit-and (inc a) 0xFFFF)) 8))))
      (write [_ a v] (write! m s a v))
      (push [_ sp v] (write! m s (bit-or 0x100 sp) v))
      (pull [_ sp] (read! m s (bit-or 0x100 (bit-and (inc sp) 0xFF))))
      (read-vector [_ a]
        (when-some [r (.-recorder s)] (recorder/fetched! r cart a false))
        (read! m s a))
      (tick [_] (set! (.-bus s) (inc (.-bus s))) (cycle! m s))
      (dmc-during-instruction? [_] (pos? (.-stolen s))))))

;; ---------------------------------------------------------------------------
;; Power, reset, and running

(def ^:const power-on-cycles
  "How many CPU cycles have gone by when the first instruction starts."
  7)

(defn assemble
  "A console with `cart` in it, all its parts wired together, but not
  switched on: its memories are as they come, and the CPU doesn't know
  where to start. `create` switches it on; nes.save-state puts another
  console's state into it instead."
  [cart sample-rate]
  (let [s #js {:bus 0 :cycles power-on-cycles :stolen 0 :irqs 0 :sink nil
               :dmaPage 0 :dmaLeft 0 :dmaByte 0 :dmaFull false :dmaHalt false :dmcWait 0
               :frames 0 :frameDone false
               :nmiLevel false :raised false :raisedAt 0 :dotsLeft 0
               :nmiPending false :nmiNow false
               :dataBus 0 :strobe 0 :held1 0 :held2 0 :shift1 0 :shift2 0
               :scrollX 0 :scrollY 0
               :irqCart (satisfies? cart/Irq cart)
               ;; dots the PPU has yet to run, and how many it can run
               ;; before the CPU might hear of it
               :owed 0 :quiet 0
               :watched false :traffic nil :recorder nil
               :bpFlags nil :bps [] :hit nil :instrPc 0 :skipExec -1}
        m (map->Machine {:cpu (cpu/create) :ppu (ppu/create)
                         ;; fetching the RESET address takes the last 2 of those cycles
                         :apu (apu/create sample-rate (- power-on-cycles 2))
                         :ram (bytes/make 0x800)
                         :cart cart :s s})]
    (when (satisfies? cart/Clocked cart)
      (let [ppu (:ppu m)] (cart/connect-clock! cart #(ppu/clock ppu))))
    (assoc m :bus (bus-for m s))))

(defn create
  "A console with the cartridge in `file` (the bytes of an iNES file),
  switched on. Throws if the cartridge's mapper isn't supported. It makes
  `sample-rate` samples of sound a second (default 48,000; see `set-sink!`).

  It starts as jsnes does, so the two keep in step: the PPU at the start of
  line 241 (but not starting vertical blank until it has been round once),
  and the CPU at the RESET address, 7 cycles in."
  ([file] (create file 48000))
  ([file sample-rate]
   (let [m (assemble (cart/load file) sample-rate)]
     (ppu/set-position! (:ppu m) 241 0)
     (cpu/jump-to-reset-vector! (:cpu m) (:bus m))
     (catch-up! m (:s m))
     m)))

(defn set-sink!
  "Send the console's sound to `f`, called with each sample as (f left
  right), 0.0 to 1.0 and the same in both (an NES has one speaker's worth
  of sound). nil for none."
  [{:keys [^js s]} f]
  (set! (.-sink s) f))

(defn press-reset!
  "Press the reset button: the CPU goes to the address at $FFFC, the PPU's
  settings are cleared, and the sound chip's channels are turned off."
  [{:keys [cpu bus ppu apu ^js s] :as m}]
  (apu/press-reset! apu)
  (when-some [r (.-recorder s)] (recorder/start-over! r))
  (cpu/press-reset! cpu bus)
  (catch-up! m s)
  (set! (.-cycles s) (+ (.-cycles s) 7))
  (doseq [reg [r/CTRL r/MASK r/W]] (r/set-reg! ppu reg 0))
  (doseq [k ["nmiPending" "nmiNow" "raised"]] (aset s k false))
  (set! (.-dmaLeft s) 0)
  (set! (.-dmcWait s) 0))

(defn set-breakpoints!
  "Stop at these breakpoints (see nes.breakpoints) from now on."
  [{:keys [^js s]} bps]
  (set! (.-bps s) (vec bps))
  (set! (.-bpFlags s) (bp/flags bps))
  (reckon-watched! s))

(defn count-traffic!
  "Start (`on?` true) or stop counting what goes over the CPU's bus."
  [{:keys [^js s]} on?]
  (when (not= on? (some? (.-traffic s)))
    (set! (.-traffic s) (when on? (traffic/create)))
    (reckon-watched! s)))

(defn take-traffic!
  "What's gone over the CPU's bus since the last call (see
  nes.traffic/take!), or nil if it isn't being counted."
  [{:keys [^js s]}]
  (some-> (.-traffic s) traffic/take!))

(defn record-code!
  "Record which of the program ROM is code and which is data in `log` (from
  nes.code-recorder/create), or stop if it's nil."
  [{:keys [^js s]} log]
  (set! (.-recorder s) log))

(defn- exec-break? [^js s pc]
  (let [flags (.-bpFlags s)]
    (if (and flags (pos? (bit-and (bytes/at flags pc) bp/flag-exec)) (not= pc (.-skipExec s)))
      (if-let [b (bp/matching (.-bps s) {:kind :exec :addr pc :pc pc})]
        (do (set! (.-hit s) {:kind :exec :addr pc :pc pc :breakpoint b})
            (set! (.-skipExec s) pc)
            true)
        false)
      (do (set! (.-skipExec s) -1) false))))

(defn- result
  "What `step!` returns: :break, true if a picture was finished, or false."
  [^js s]
  (cond
    (.-hit s) :break
    (.-frameDone s) (do (set! (.-frameDone s) false) true)
    :else false))

(defn- nmi! [{:keys [cpu bus]} ^js s]
  (when-some [t (.-traffic s)] (traffic/nmi! t))
  (when-some [r (.-recorder s)] (recorder/interrupted! r true))
  (set! (.-bus s) 0)
  (cpu/nmi! cpu bus)
  (set! (.-cycles s) (+ (.-cycles s) (.-bus s))))

(def ^:private i-flag 0x04)

(def ^:private irq-delay
  "How many PPU dots before the end of an instruction the IRQ line must be
  down for the CPU to take the interrupt after it: 5, the same rule as for
  NMI (see `step!`). Found by blargg's mmc3_test_2/4-scanline_timing, which
  passes with 5 and fails with 4 or 6."
  5)

(defn- short-branch?
  "Was the instruction at `pc` a taken branch that stayed in its page? That
  is, one that took 3 cycles."
  [m ^js s pc]
  (and (== 0x10 (bit-and (peek-cpu m pc) 0x1F))
       (== 3 (- (.-bus s) (.-stolen s)))))

(defn- irq-allowed?
  "Does the I flag let an IRQ in after the instruction at `pc`, which ran
  with P = `p-before`?"
  [^Machine m pc p-before]
  (let [op (peek-cpu m pc)]
    (zero? (bit-and (if (or (== op 0x40) (== op 0x00))       ; RTI, BRK
                      (reg (.-cpu m) :p)
                      p-before)
                    i-flag))))

(defn- irq-due?
  "Is the cartridge or the sound chip asking for an IRQ, and will the CPU
  take it after the instruction at `pc`, which ran with P = `p-before`? The
  CPU looks at the line as the instruction's second-to-last cycle ends, so
  a request that comes later waits for the next instruction."
  [^Machine m ^js s pc p-before]
  (and (or (and (pos? (bit-and (.-irqs s) 2))
                (or (pos? (bit-and (.-irqs s) 4)) (not (short-branch? m s pc))))
           (and (.-irqCart s)
                (let [at (cart/irq-since (.-cart m))]
                  (and (>= at 0)
                       ;; (asked first, as the PPU has to catch up for the next)
                       (irq-allowed? m pc p-before)
                       (do (catch-up! m s) true)
                       (>= (- (ppu/clock (.-ppu m)) at) irq-delay)))))
       (irq-allowed? m pc p-before)))

(defn- irq! [{:keys [cpu bus]} ^js s]
  (when-some [r (.-recorder s)] (recorder/interrupted! r false))
  (set! (.-bus s) 0)
  ;; two cycles of the CPU getting ready, with nothing on the bus, as for NMI
  (cpu/tick bus)
  (cpu/tick bus)
  (cpu/take-irq! cpu bus)
  (set! (.-cycles s) (+ (.-cycles s) (.-bus s))))

(defn- run-step!
  "`step!`, but the PPU may be left behind.

  Run one instruction (and take an NMI after it, if one is due). Returns
  true if the PPU finished a picture meanwhile, :break if a breakpoint went
  off (see `take-hit!`), otherwise false. With `breakpoints?` false,
  breakpoints are ignored.

  Two things can take a step instead of an instruction: the CPU being held
  for sprite DMA (the step ends early if a picture is finished meanwhile),
  and an NMI that's due straight away. (The sound chip's DMA happens inside
  an instruction: see `hold!`.)"
  [^Machine m breakpoints?]
  (let [cpu (.-cpu m), bus (.-bus m), ^js s (.-s m)]
  ;; held for DMA
    (loop []
      (when (and (pos? (.-dmaLeft s)) (not (.-frameDone s)))
        (dma-cycle! m s -1)
        (set! (.-cycles s) (inc (.-cycles s)))
        (recur)))
    (cond
      (.-frameDone s) (result s)

      (.-nmiNow s)
      (do (set! (.-nmiNow s) false)
          (set! (.-nmiPending s) false)
          (set! (.-raised s) false)
          (nmi! m s)
          (result s))

      :else
      (let [pc (reg cpu :pc)]
        (if (and breakpoints? (exec-break? s pc))
          :break
          (do
            (set! (.-instrPc s) pc)
        ;; an NMI that rose too late in the last instruction: after this one
            (when (.-raised s)
              (set! (.-nmiPending s) true)
              (set! (.-raised s) false))
            (set! (.-bus s) 0)
            (set! (.-stolen s) 0)
            (set! (.-dotsLeft s) 0)
            (let [p-before (reg cpu :p)
                  c (cpu/step! cpu bus)]
              (when-not c
                (catch-up! m s)
                (throw (ex-info (str "The CPU has stopped: the instruction at $" (.toString pc 16)
                                     " jams a real 6502. Reset or load a ROM to start again.")
                                {:pc pc})))
          ;; cycles that didn't use the bus
              (let [all (+ c (.-stolen s))]
                (while (< (.-bus s) all)
                  (set! (.-bus s) (inc (.-bus s)))
                  (cycle! m s)))
              (set! (.-cycles s) (+ (.-cycles s) (.-bus s)))
          ;; an NMI that rose in this instruction, early enough: next
              (when ^boolean (.-raised s)
                (when (>= (+ (* 3 (- (.-bus s) (.-raisedAt s))) (.-dotsLeft s)) 5)
                  (set! (.-nmiNow s) true)
                  (set! (.-raised s) false)))
              (cond
                (.-nmiPending s)
                (do (set! (.-nmiPending s) false)
                    (nmi! m s))
                (irq-due? m s pc p-before)
                (irq! m s)))
            (when-not breakpoints? (set! (.-hit s) nil))
            (result s)))))))

(defn step!
  "Run one instruction (and take an NMI after it, if one is due). Returns
  true if the PPU finished a picture meanwhile, :break if a breakpoint went
  off (see `take-hit!`), otherwise false. With `breakpoints?` false,
  breakpoints are ignored. (A step can also be the CPU being held for sprite
  DMA, or an NMI: see `run-step!`.)"
  ([m] (step! m true))
  ([^Machine m breakpoints?]
   (let [r (run-step! m breakpoints?)]
     (catch-up! m (.-s m))
     r)))

(defn take-hit!
  "The breakpoint hit that stopped the last `step!`, and forget it."
  [{:keys [^js s]}]
  (let [h (.-hit s)] (set! (.-hit s) nil) h))

(defn frame!
  "Run until the PPU finishes a picture. Returns nil, or a breakpoint hit
  if one stopped it first."
  [^Machine m]
  (loop []
    (let [r (run-step! m true)]
      (if (false? r)
        (recur)
        (do (catch-up! m (.-s m))
            (when (keyword-identical? r :break) (take-hit! m)))))))

(defn picture!
  "The current picture, in colors (0x00BBGGRR), into `out` (a Uint32Array
  of 256x240)."
  [{:keys [ppu]} out]
  (render/colors! out (:picture ppu) master-palette))
