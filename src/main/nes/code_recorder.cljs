(ns nes.code-recorder
  "Recording the code/data log (see nes.code-log) on our own console.

  The CPU tells its bus what each read is for (nes.cpu.core/Bus), so there's
  nothing to work out: an opcode fetch is code, and so are the operand bytes
  after it; a read of data is data; and a dummy read, which a 6502 makes and
  ignores, is neither. nes.machine passes on the ones that matter here, and
  only while there's a recorder.

  The cartridge says where in its program ROM an address is at the moment
  (nes.cartridge/prg-offset), whichever banks are switched in.

  To see where subroutines start, it remembers what the last instruction
  was: after a JSR, the next opcode fetched is a subroutine's first. The
  same goes for jump tables. An interrupt can come in between, so what was
  pending is put aside until its RTI."
  (:require [nes.cartridge :as cart]
            [nes.code-log :as cl]
            [zeropage.opcodes :as ops]))

(defn- table
  "A byte for each opcode: `(f info)`, or `other` if it isn't an instruction."
  [f other]
  (let [a (js/Uint8Array. 256)]
    (.fill a other)
    (doseq [[op info] ops/all-opcodes] (aset a op (f info)))
    a))

(def ^:private sizes (table :size 1))

(def ^:private data-flags
  "How an instruction's data reads are marked: LDA ($nn),Y and the like read
  data through a pointer."
  (table #(if (#{:izx :izy} (:mode %)) (bit-or cl/flag-data cl/flag-indirect-data) cl/flag-data)
         cl/flag-data))

;; What the last instruction means for the next one
(def ^:private ^:const JUMPED 1)     ; JMP ($nnnn)
(def ^:private ^:const RETURNED 2)   ; RTS
(def ^:private ^:const CALLED 3)     ; JSR

(def ^:private ^:const IN-NMI 0x10)  ; in `interrupted`, this one was an NMI

(defn create
  "An empty log for a program ROM of `prg-size` bytes."
  [prg-size]
  #js {:flags (js/Uint8Array. prg-size)
       :extra (js/Uint8Array. prg-size)
       :calls (js/Uint32Array. prg-size)
       :frames 0
       ;; the instruction running: from its address up to the next one's
       :start 0 :end 0
       :dataFlags cl/flag-data
       :pending 0
       ;; for each interrupt being handled, what was pending when it came
       :interrupted #js []
       :nmis 0})                       ; how many of those are NMIs

(defn- mark! [^js array i bits]
  (aset array i (bit-or (aget array i) bits)))

(defn- window-bits
  "The flag bits for the 8 KB window `addr` is in."
  [addr]
  (bit-shift-left (bit-and (bit-shift-right addr 13) 3) 2))

(defn- mark-rom!
  "Mark the ROM byte at CPU address `addr`, if it's a ROM address."
  [^js log cart addr bits]
  (when (<= 0x8000 addr 0xFFFF)
    (mark! (.-flags log) (cart/prg-offset cart addr) (bit-or bits (window-bits addr)))))

(defn- after-jsr?
  "Is `addr` just after a JSR, where its RTS returns to?"
  [cart addr]
  (and (>= addr 0x8003) (== 0x20 (cart/cpu-read cart (- addr 3)))))

(defn- arrived!
  "The instruction at `addr`, offset `i` in the ROM, was reached by `how`."
  [^js log cart addr i how]
  (cond
    (== how CALLED)
    (let [^js calls (.-calls log)]
      (mark! (.-extra log) i cl/extra-subroutine)
      (aset calls i (inc (aget calls i))))

    ;; An RTS that isn't returning from a JSR is the 'push an address, then
    ;; RTS' way of using a jump table
    (or (== how JUMPED) (and (== how RETURNED) (not (after-jsr? cart addr))))
    (mark! (.-flags log) i cl/flag-indirect-code)))

(defn- leave-interrupt!
  "RTI: back to what was going on before the last interrupt. Returns what
  was pending then."
  [^js log]
  (let [^js interrupted (.-interrupted log)]
    (if (zero? (.-length interrupted))
      0
      (let [was (.pop interrupted)]
        (when (pos? (bit-and was IN-NMI)) (set! (.-nmis log) (dec (.-nmis log))))
        (bit-and was 3)))))

(defn ran!
  "The CPU has fetched opcode `op` from `addr`, to run it."
  [^js log cart addr op]
  (let [end (+ addr (aget sizes op))]
    (when (>= addr 0x8000)
      (let [i (cart/prg-offset cart addr)]
        (mark! (.-extra log) i (bit-or cl/extra-instruction
                                       (if (pos? (.-nmis log)) cl/extra-nmi cl/extra-main)))
        (when (pos? (.-pending log)) (arrived! log cart addr i (.-pending log)))
        (loop [a addr]
          (when (< a end)
            (mark-rom! log cart a cl/flag-code)
            (recur (inc a))))))
    (set! (.-start log) addr)
    (set! (.-end log) end)
    (set! (.-dataFlags log) (aget data-flags op))
    (set! (.-pending log) (case op
                            0x6C JUMPED
                            0x60 RETURNED
                            0x20 CALLED
                            0x40 (leave-interrupt! log)
                            0))))

(defn data!
  "The CPU has read data from `addr`. (An immediate operand is read as data
  too, but it's part of the instruction.)"
  [^js log cart addr]
  (when-not (and (< (.-start log) addr) (< addr (.-end log)))
    (mark-rom! log cart addr (.-dataFlags log))))

(defn fetched!
  "Something other than an instruction has read `addr`: DMA, or an interrupt
  looking up its handler. `sample?` if it was the sound chip."
  [log cart addr sample?]
  (mark-rom! log cart addr (if sample? (bit-or cl/flag-data cl/flag-sample) cl/flag-data)))

(defn interrupted!
  "The CPU is taking an interrupt, an NMI or an IRQ."
  [^js log nmi?]
  (let [^js interrupted (.-interrupted log)]
    ;; A game needn't ever RTI. Then these would pile up: after a few, the
    ;; oldest isn't coming back.
    (when (>= (.-length interrupted) 8)
      (when (pos? (bit-and (.shift interrupted) IN-NMI)) (set! (.-nmis log) (dec (.-nmis log)))))
    (.push interrupted (bit-or (.-pending log) (if nmi? IN-NMI 0)))
    (when nmi? (set! (.-nmis log) (inc (.-nmis log))))
    (set! (.-pending log) 0)))

(defn start-over!
  "The Reset button: whatever was going on isn't any more."
  [^js log]
  (set! (.-interrupted log) #js [])
  (set! (.-nmis log) 0)
  (set! (.-pending log) 0))

(defn frame! [^js log]
  (set! (.-frames log) (inc (.-frames log))))
