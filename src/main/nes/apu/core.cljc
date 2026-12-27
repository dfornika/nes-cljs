(ns nes.apu.core
  "The APU ('audio processing unit'): the NES's sound chip, one CPU cycle
  at a time. It's on the same piece of silicon as the CPU.

  It has five channels, each a number that wobbles: two pulse waves, a
  triangle and a noise (nes.apu.channels), and the DMC, which plays
  recorded samples. A mixer adds them into the one signal that goes to the
  TV. The game sets them up through registers:

    $4000-$4003  pulse 1
    $4004-$4007  pulse 2
    $4008-$400B  triangle
    $400C-$400F  noise
    $4010-$4013  the DMC
    $4015        write: channels on and off. Read: which are still going,
                 and which of the two interrupts are waiting
    $4017        write: the frame counter

  ## The frame counter

  A clock that ticks about 240 times a second (every 7457 CPU cycles) and
  paces everything slower than a waveform: fades, note lengths, sweeps. It
  goes around in 4 steps, or 5 if $4017 bit 7 is set. At the end of the
  4-step round it can interrupt the CPU (unless $4017 bit 6 is set), 60
  times a second; most games turn that off and use the PPU's NMI.

  ## The DMC

  'Delta modulation channel'. It plays a sample from the cartridge, a bit
  at a time: 1 moves its level (0-127) up by 2, 0 moves it down by 2. Its
  bytes come over the CPU's bus: when it needs one (`dma-wanted?`), the
  console holds the CPU for a few cycles, reads the byte at `dma-address`
  and hands it over with `dma-done!` (see nes.machine). It can loop, or
  interrupt the CPU at the end. Games also write its level directly
  ($4011), to play samples by hand.

  ## Sound out

  `tick!` runs one CPU cycle. There are 1,789,773 of those a second, and a
  speaker wants 48,000 samples, so each sample is the average of the
  signal over the 37 or so cycles it covers. When one is ready `tick!`
  returns true, and `sample` is it, from 0.0 to 1.0.

  The state is two arrays, like the PPU's, so an APU copies easily and
  works in the browser and on the JVM."
  (:require [nes.apu.channels :as ch]
            [nes.bytes :as bytes]))

(defrecord APU
           [state     ; 32-bit words: the channels' (nes.apu.channels), then these below
            signal    ; floating-point numbers: the mixer's
            waves])   ; bytes: each channel's last `wave-size` levels, for showing

(def ^:const cpu-hz "CPU cycles per second (NTSC)." 1789773)

;; The rest of `state`, after the channels
(def ^:const CYCLE 96)         ; CPU cycles so far
(def ^:const FRAME-CLOCK 97)   ; cycles into the frame counter's round
(def ^:const FIVE-STEP 98)     ; 1 for 5 steps, 0 for 4
(def ^:const FRAME-IRQ-OFF 99)
(def ^:const FRAME-IRQ 100)    ; 1 while the frame counter's interrupt waits
(def ^:const FRAME-RESET 101)  ; cycles until a write to $4017 takes effect, or 0
(def ^:const FRAME-WRITTEN 102) ; the last value written to $4017
(def ^:const SETTLE 103)       ; 1 if a length or halt bit was written this cycle
(def ^:const CHANGED 104)      ; 1 if the mixed signal may have changed
(def ^:const PHASE 105)        ; how far through the current sample
(def ^:const HELD 106)         ; cycles the signal has been at its present level
(def ^:const SAMPLE-HZ 107)
(def ^:const QUIET 108)        ; cycles gone by but not counted yet (see `tick!`)
(def ^:const DUE 109)          ; how many there can be before something happens
;; the DMC
(def ^:const DMC-TIMER 110)
(def ^:const DMC-PERIOD 111)
(def ^:const DMC-LEVEL 112)    ; 0-127
(def ^:const DMC-BITS 113)     ; the bits being played, bottom one first
(def ^:const DMC-LEFT 114)     ; how many are left (1-8)
(def ^:const DMC-SILENT 115)   ; 1 if there was no byte to play
(def ^:const DMC-BUFFER 116)   ; the next byte
(def ^:const DMC-FULL 117)     ; 1 if there is one
(def ^:const DMC-FROM 118)     ; the sample's address and length, as set
(def ^:const DMC-SIZE 119)
(def ^:const DMC-ADDR 120)     ; the next byte's address, and how many to go
(def ^:const DMC-TO-GO 121)
(def ^:const DMC-LOOP 122)
(def ^:const DMC-IRQ-ON 123)
(def ^:const DMC-IRQ 124)      ; 1 while the DMC's interrupt waits
(def ^:const DMC-WANTS 125)    ; 1 while it waits for a byte from the bus
(def ^:const DMC-START 126)    ; cycles until a sample just started asks for its first
;; for looking and listening (see the end of this file)
(def ^:const MUTED 127)        ; a bit for each of `channel-ids`, 1 to leave it out
(def ^:const RECORDING 128)    ; 1 to keep the channels' levels in `waves`
(def ^:const WAVE-AT 129)      ; where in `waves` the next ones go
(def ^:const LEVELS 130)       ; the channels' levels in the signal now, packed (see `mix!`)
(def ^:const state-size 131)

(def channel-ids "The five channels." [:pulse-1 :pulse-2 :triangle :noise :dmc])
(def ^:const wave-size "How many samples of each channel `waves` holds: 43 ms." 2048)

;; `signal`
(def ^:const LEVEL 0)          ; the mixed signal now
(def ^:const SUM 1)            ; the signal added up over this sample's cycles
(def ^:const COUNT 2)          ; how many cycles that is
(def ^:const SAMPLE 3)         ; the last sample finished

(def dmc-periods
  "The DMC's 16 speeds, in CPU cycles per bit."
  [428 380 340 320 286 254 226 214 190 160 142 128 106 84 72 54])

(defn- st [^APU apu] (.-state apu))

;; ---------------------------------------------------------------------------
;; Quiet cycles
;;
;; In most cycles nothing happens but counting: five timers, the frame
;; counter and a few more all move by 1. Doing that 1.8 million times a
;; second was a fifth of the emulator's time. So `tick!` only counts the
;; cycles that have gone by (QUIET) until one in which something happens
;; is DUE, and `count-quiet!` moves everything at once. That also has to
;; happen before the CPU sees or changes anything.

(defn- count-timer! [a i n]
  (let [t (bytes/word-at a i)]
    (when-not (== t ch/asleep) (bytes/put-word! a i (- t n)))))

(defn- add! [a i n]
  (bytes/put-word! a i (+ (bytes/word-at a i) n)))

(defn- count-quiet!
  "Count `n` cycles in which nothing happened."
  [a n]
  (count-timer! a (+ ch/PULSE-1 ch/TIMER) n)
  (count-timer! a (+ ch/PULSE-2 ch/TIMER) n)
  (count-timer! a (+ ch/TRIANGLE ch/TIMER) n)
  (count-timer! a (+ ch/NOISE ch/TIMER) n)
  (count-timer! a DMC-TIMER n)
  (add! a CYCLE n)
  (add! a FRAME-CLOCK n)
  (add! a PHASE (* n (bytes/word-at a SAMPLE-HZ)))
  (add! a HELD n))

(defn- catch-up!
  "Count the quiet cycles so far, because the CPU is about to change
  something; and look at everything in the next one."
  [a]
  (count-quiet! a (bytes/word-at a QUIET))
  (bytes/put-word! a QUIET 0)
  (bytes/put-word! a DUE 1))

(defn- cycles-to-frame-step
  "How many cycles until the frame counter does something, or fewer."
  [a]
  (let [n (bytes/word-at a FRAME-CLOCK)]
    (cond
      (< n 7457) (- 7457 n)
      (< n 14913) (- 14913 n)
      (< n 22371) (- 22371 n)
      (< n 29828) (- 29828 n)
      (and (< n 37281) (== 1 (bytes/word-at a FIVE-STEP))) (- 37281 n)
      :else 1)))

(defn- sooner
  "The smaller of two numbers of cycles. (`min` is a function call.)"
  [a b]
  (if (< a b) a b))

(defn- cycles-until-due
  "How many cycles from now something will happen: 1 for the next one."
  [a]
  (if (pos? (+ (bytes/word-at a FRAME-RESET) (bytes/word-at a DMC-START)))
    1
    (-> (cycles-to-frame-step a)
        (sooner (inc (quot (- cpu-hz 1 (bytes/word-at a PHASE)) (bytes/word-at a SAMPLE-HZ))))
        (sooner (inc (bytes/word-at a (+ ch/PULSE-1 ch/TIMER))))
        (sooner (inc (bytes/word-at a (+ ch/PULSE-2 ch/TIMER))))
        (sooner (inc (bytes/word-at a (+ ch/TRIANGLE ch/TIMER))))
        (sooner (inc (bytes/word-at a (+ ch/NOISE ch/TIMER))))
        (sooner (inc (bytes/word-at a DMC-TIMER))))))

;; ---------------------------------------------------------------------------
;; The mixer

(defn mix
  "The five channels' levels as one signal, 0.0 to 1.0. The chip adds them
  with resistors, so the sum isn't quite straight: loud channels squash
  each other a little (https://www.nesdev.org/wiki/APU_Mixer)."
  [pulse-1 pulse-2 triangle noise dmc]
  (let [pulses (+ pulse-1 pulse-2)
        others (+ (/ triangle 8227.0) (/ noise 12241.0) (/ dmc 22638.0))]
    (+ (if (zero? pulses) 0.0 (/ 95.88 (+ (/ 8128.0 pulses) 100.0)))
       (if (zero? others) 0.0 (/ 159.79 (+ (/ 1.0 others) 100.0))))))

(defn levels
  "What each channel is putting out now: {:pulse-1 :pulse-2 :triangle
  :noise} from 0 to 15, and :dmc from 0 to 127."
  [apu]
  (let [a (st apu)]
    {:pulse-1 (ch/pulse-level a ch/PULSE-1)
     :pulse-2 (ch/pulse-level a ch/PULSE-2)
     :triangle (ch/triangle-level a)
     :noise (ch/noise-level a)
     :dmc (bytes/word-at a DMC-LEVEL)}))

(defn- add-up!
  "Count the present level into the sample, for the cycles it has held."
  [a signal]
  (let [n (bytes/word-at a HELD)]
    (bytes/put-double! signal SUM (+ (bytes/double-at signal SUM) (* n (bytes/double-at signal LEVEL))))
    (bytes/put-double! signal COUNT (+ (bytes/double-at signal COUNT) n))
    (bytes/put-word! a HELD 0)))

(defn- mix!
  "A channel has moved on: work out the signal again, if that changed a
  level. (Often it doesn't: a pulse's 8 steps are only two levels.)"
  [a signal]
  (bytes/put-word! a CHANGED 0)
  (let [muted (bytes/word-at a MUTED)
        pulse-1 (if (bit-test muted 0) 0 (ch/pulse-level a ch/PULSE-1))
        pulse-2 (if (bit-test muted 1) 0 (ch/pulse-level a ch/PULSE-2))
        triangle (if (bit-test muted 2) 0 (ch/triangle-level a))
        noise (if (bit-test muted 3) 0 (ch/noise-level a))
        dmc (if (bit-test muted 4) 0 (bytes/word-at a DMC-LEVEL))
        levels (bit-or pulse-1 (bit-shift-left pulse-2 4) (bit-shift-left triangle 8)
                       (bit-shift-left noise 12) (bit-shift-left dmc 16))]
    (when-not (== levels (bytes/word-at a LEVELS))
      (bytes/put-word! a LEVELS levels)
      (add-up! a signal)
      (bytes/put-double! signal LEVEL (mix pulse-1 pulse-2 triangle noise dmc)))))

(defn- keep-levels!
  "Add the channels' present levels to `waves`."
  [a waves]
  (let [at (bytes/word-at a WAVE-AT)]
    (bytes/put! waves at (ch/pulse-level a ch/PULSE-1))
    (bytes/put! waves (+ at wave-size) (ch/pulse-level a ch/PULSE-2))
    (bytes/put! waves (+ at (* 2 wave-size)) (ch/triangle-level a))
    (bytes/put! waves (+ at (* 3 wave-size)) (ch/noise-level a))
    (bytes/put! waves (+ at (* 4 wave-size)) (bytes/word-at a DMC-LEVEL))
    (bytes/put-word! a WAVE-AT (bit-and (inc at) (dec wave-size)))))

(defn- finish-sample! [a signal]
  (add-up! a signal)
  (bytes/put-double! signal SAMPLE (/ (bytes/double-at signal SUM) (bytes/double-at signal COUNT)))
  (bytes/put-double! signal SUM 0.0)
  (bytes/put-double! signal COUNT 0.0))

(defn sample
  "The last sample finished, 0.0 to 1.0."
  [^APU apu]
  (bytes/double-at (.-signal apu) SAMPLE))

;; ---------------------------------------------------------------------------
;; The frame counter

(defn- quarter! [a]
  (ch/quarter-frame! a)
  (ch/rouse! a)
  (bytes/put-word! a CHANGED 1))

(defn- half! [a]
  (ch/quarter-frame! a)
  (ch/half-frame! a)
  (ch/rouse! a)
  (bytes/put-word! a CHANGED 1))

(defn- frame-irq! [a]
  (when (zero? (bytes/word-at a FRAME-IRQ-OFF))
    (bytes/put-word! a FRAME-IRQ 1)))

(defn- frame-step!
  "The frame counter has reached cycle `n` of its round. (The interrupt is
  asked for three cycles running, so a game that clears it on the first
  gets it again.)"
  [a n]
  (if (== 1 (bytes/word-at a FIVE-STEP))
    (case (int n)
      (7457 22371) (quarter! a)
      (14913 37281) (half! a)
      37282 (bytes/put-word! a FRAME-CLOCK 0)
      nil)
    (case (int n)
      (7457 22371) (quarter! a)
      14913 (half! a)
      29828 (frame-irq! a)
      29829 (do (frame-irq! a) (half! a))
      29830 (do (frame-irq! a) (bytes/put-word! a FRAME-CLOCK 0))
      nil)))

(defn- even-cycle? [a] (zero? (bit-and (bytes/word-at a CYCLE) 1)))

(defn- write-frame-counter!
  "$4017: SI-- ----. 5 steps rather than 4; no interrupt (and forget one
  that's waiting). The round starts again 3 or 4 cycles later: the chip
  works on every second CPU cycle, so it depends which this is."
  [a value]
  (bytes/put-word! a FRAME-WRITTEN value)
  (bytes/put-word! a FRAME-IRQ-OFF (bit-and (bit-shift-right value 6) 1))
  (when (bit-test value 6) (bytes/put-word! a FRAME-IRQ 0))
  (bytes/put-word! a FRAME-RESET (if (even-cycle? a) 3 4)))

(defn- frame-reset! [a]
  (let [left (dec (bytes/word-at a FRAME-RESET))]
    (bytes/put-word! a FRAME-RESET left)
    (when (zero? left)
      (bytes/put-word! a FRAME-CLOCK 0)
      (bytes/put-word! a FIVE-STEP (bit-shift-right (bytes/word-at a FRAME-WRITTEN) 7))
      ;; the 5-step round begins with a step
      (when (== 1 (bytes/word-at a FIVE-STEP)) (half! a)))))

;; ---------------------------------------------------------------------------
;; The DMC

(defn- restart-sample! [a]
  (bytes/put-word! a DMC-ADDR (bytes/word-at a DMC-FROM))
  (bytes/put-word! a DMC-TO-GO (bytes/word-at a DMC-SIZE)))

(defn- step-dmc!
  "The DMC's timer ran out: play the next bit."
  [a]
  (bytes/put-word! a DMC-TIMER (dec (bytes/word-at a DMC-PERIOD)))
  (when (zero? (bytes/word-at a DMC-SILENT))
    (let [bits (bytes/word-at a DMC-BITS)
          level (bytes/word-at a DMC-LEVEL)]
      (if (bit-test bits 0)
        (when (<= level 125) (bytes/put-word! a DMC-LEVEL (+ level 2)))
        (when (>= level 2) (bytes/put-word! a DMC-LEVEL (- level 2))))
      (bytes/put-word! a DMC-BITS (bit-shift-right bits 1))
      (bytes/put-word! a CHANGED 1)))
  (let [left (dec (bytes/word-at a DMC-LEFT))]
    (if (pos? left)
      (bytes/put-word! a DMC-LEFT left)
      ;; all 8 played: on to the next byte, if it's here
      (do (bytes/put-word! a DMC-LEFT 8)
          (if (zero? (bytes/word-at a DMC-FULL))
            (bytes/put-word! a DMC-SILENT 1)
            (do (bytes/put-word! a DMC-SILENT 0)
                (bytes/put-word! a DMC-BITS (bytes/word-at a DMC-BUFFER))
                (bytes/put-word! a DMC-FULL 0)
                (when (pos? (bytes/word-at a DMC-TO-GO))
                  (bytes/put-word! a DMC-WANTS 1))))))))

(defn- dmc-start! [a]
  (let [left (dec (bytes/word-at a DMC-START))]
    (bytes/put-word! a DMC-START left)
    (when (and (zero? left)
               (zero? (bytes/word-at a DMC-FULL))
               (pos? (bytes/word-at a DMC-TO-GO)))
      (bytes/put-word! a DMC-WANTS 1))))

(defn dma-wanted?
  "Is the DMC waiting for a byte of its sample?"
  [^APU apu]
  (let [a (.-state apu)] (== 1 (bytes/word-at a DMC-WANTS))))

(defn dma-address
  "The address of the byte the DMC is waiting for, $8000-$FFFF."
  [apu]
  (let [a (st apu)] (bytes/word-at a DMC-ADDR)))

(defn dma-done!
  "Here is the byte the DMC was waiting for."
  [apu value]
  (let [a (st apu)]
    (bytes/put-word! a DMC-WANTS 0)
    (when (pos? (bytes/word-at a DMC-TO-GO))
      (bytes/put-word! a DMC-BUFFER value)
      (bytes/put-word! a DMC-FULL 1)
      (let [addr (bytes/word-at a DMC-ADDR)
            to-go (dec (bytes/word-at a DMC-TO-GO))]
        (bytes/put-word! a DMC-ADDR (if (== addr 0xFFFF) 0x8000 (inc addr)))
        (bytes/put-word! a DMC-TO-GO to-go)
        (when (zero? to-go)
          (cond
            (== 1 (bytes/word-at a DMC-LOOP)) (restart-sample! a)
            (== 1 (bytes/word-at a DMC-IRQ-ON)) (bytes/put-word! a DMC-IRQ 1)))))))

(defn- write-dmc!
  "  $4010  IL-- RRRR  interrupt at the end?, loop?, speed
  $4011  -DDD DDDD  the level, directly
  $4012  AAAA AAAA  the sample's address: $C000 + 64 x this
  $4013  LLLL LLLL  its length in bytes: 16 x this, + 1"
  [a n value]
  (case (int n)
    0 (do (bytes/put-word! a DMC-IRQ-ON (bit-shift-right value 7))
          (when-not (bit-test value 7) (bytes/put-word! a DMC-IRQ 0))
          (bytes/put-word! a DMC-LOOP (bit-and (bit-shift-right value 6) 1))
          (bytes/put-word! a DMC-PERIOD (nth dmc-periods (bit-and value 0x0F))))
    1 (bytes/put-word! a DMC-LEVEL (bit-and value 0x7F))
    2 (bytes/put-word! a DMC-FROM (+ 0xC000 (* 64 value)))
    3 (bytes/put-word! a DMC-SIZE (inc (* 16 value)))))

;; ---------------------------------------------------------------------------
;; $4015, and the registers together

(defn irq?
  "Is the chip asking to interrupt the CPU?"
  [^APU apu]
  (let [a (.-state apu)]
    (pos? (bit-or (bytes/word-at a FRAME-IRQ) (bytes/word-at a DMC-IRQ)))))

(defn status
  "What $4015 would read, without the side effect: ID-D NT21, the DMC's
  and the frame counter's interrupts, then the channels still going."
  [apu]
  (let [a (st apu)]
    (bit-or (if (ch/sounding? a ch/PULSE-1) 0x01 0)
            (if (ch/sounding? a ch/PULSE-2) 0x02 0)
            (if (ch/sounding? a ch/TRIANGLE) 0x04 0)
            (if (ch/sounding? a ch/NOISE) 0x08 0)
            (if (pos? (bytes/word-at a DMC-TO-GO)) 0x10 0)
            (if (== 1 (bytes/word-at a FRAME-IRQ)) 0x40 0)
            (if (== 1 (bytes/word-at a DMC-IRQ)) 0x80 0))))

(defn read-status!
  "The CPU reads $4015. That clears the frame counter's interrupt."
  [apu]
  (let [a (st apu), v (status apu)]
    (bytes/put-word! a FRAME-IRQ 0)
    v))

(defn- write-status! [a value]
  (ch/enable! a ch/PULSE-1 (bit-test value 0))
  (ch/enable! a ch/PULSE-2 (bit-test value 1))
  (ch/enable! a ch/TRIANGLE (bit-test value 2))
  (ch/enable! a ch/NOISE (bit-test value 3))
  (bytes/put-word! a DMC-IRQ 0)
  (if (bit-test value 4)
    (when (zero? (bytes/word-at a DMC-TO-GO))
      (restart-sample! a)
      (bytes/put-word! a DMC-START (if (even-cycle? a) 3 4)))
    (do (bytes/put-word! a DMC-TO-GO 0)
        (bytes/put-word! a DMC-WANTS 0))))

(defn write!
  "The CPU writes `value` to `addr`, one of the chip's registers ($4000-
  $4013, $4015, $4017)."
  [apu addr value]
  (let [a (st apu), n (bit-and addr 3)]
    (catch-up! a)
    (cond
      (< addr 0x4004) (ch/write-pulse! a ch/PULSE-1 n value)
      (< addr 0x4008) (ch/write-pulse! a ch/PULSE-2 n value)
      (< addr 0x400C) (ch/write-triangle! a n value)
      (< addr 0x4010) (ch/write-noise! a n value)
      (< addr 0x4014) (write-dmc! a n value)
      (== addr 0x4015) (write-status! a value)
      (== addr 0x4017) (write-frame-counter! a value))
    (bytes/put-word! a SETTLE 1)
    (bytes/put-word! a CHANGED 1)))

;; ---------------------------------------------------------------------------
;; Power, and time passing

(def ^:private head-start
  "The frame counter starts a few cycles before the CPU does: at power on
  and reset it's as if the game had written to $4017 about 9 cycles before
  its first instruction."
  4)

(defn create
  "An APU at power on, making `sample-rate` samples a second. `cycle` is
  the CPU's cycle count so far."
  [sample-rate cycle]
  (let [a (bytes/make-words state-size)]
    (ch/power-on! a)
    (doseq [[i v] {CYCLE cycle, FRAME-CLOCK head-start, SAMPLE-HZ sample-rate, CHANGED 1
                   DMC-PERIOD (first dmc-periods), ;; its timer runs out on odd cycles, as it does on every other
                   ;; setting (they're all even): that decides which turn its DMA gets
                   DMC-TIMER (- (first dmc-periods) 2)
                   DMC-LEFT 8, DMC-SILENT 1, DMC-FROM 0xC000, DMC-SIZE 1}]
      (bytes/put-word! a i v))
    (->APU a (bytes/make-doubles 4) (bytes/make (* wave-size (count channel-ids))))))

(defn press-reset!
  "What the Reset button does: every channel off, and the frame counter
  starts again with the settings it had."
  [apu]
  (let [a (st apu)]
    (write! apu 0x4015 0)
    (bytes/put-word! a FRAME-IRQ 0)
    (bytes/put-word! a FRAME-RESET 1)
    (frame-reset! a)
    (bytes/put-word! a FRAME-CLOCK head-start)))

(defn on-even-cycle?
  "Is this an even CPU cycle? The chip, and DMA, work in pairs of cycles."
  [^APU apu]
  (let [a (.-state apu)]
    (zero? (bit-and (+ (bytes/word-at a CYCLE) (bytes/word-at a QUIET)) 1))))

(defn- step-waveforms! [a]
  (let [p1 (bytes/word-at a (+ ch/PULSE-1 ch/TIMER))
        p2 (bytes/word-at a (+ ch/PULSE-2 ch/TIMER))
        triangle (bytes/word-at a (+ ch/TRIANGLE ch/TIMER))
        noise (bytes/word-at a (+ ch/NOISE ch/TIMER))
        dmc (bytes/word-at a DMC-TIMER)]
    (if (pos? p1)
      (count-timer! a (+ ch/PULSE-1 ch/TIMER) 1)
      (do (ch/step-pulse! a ch/PULSE-1) (bytes/put-word! a CHANGED 1)))
    (if (pos? p2)
      (count-timer! a (+ ch/PULSE-2 ch/TIMER) 1)
      (do (ch/step-pulse! a ch/PULSE-2) (bytes/put-word! a CHANGED 1)))
    (if (pos? triangle)
      (count-timer! a (+ ch/TRIANGLE ch/TIMER) 1)
      (do (ch/step-triangle! a) (bytes/put-word! a CHANGED 1)))
    (if (pos? noise)
      (count-timer! a (+ ch/NOISE ch/TIMER) 1)
      (do (ch/step-noise! a) (bytes/put-word! a CHANGED 1)))
    (if (pos? dmc)
      (bytes/put-word! a DMC-TIMER (dec dmc))
      (step-dmc! a))))

(defn- eventful-cycle!
  "Run a cycle in which something happens. Returns true if a sample is ready."
  [^APU apu]
  (let [a (.-state apu)
        signal (.-signal apu)
        frame-clock (inc (bytes/word-at a FRAME-CLOCK))]
    (add! a CYCLE 1)
    (bytes/put-word! a FRAME-CLOCK frame-clock)
    (when (>= frame-clock 7457) (frame-step! a frame-clock))
    (when (pos? (bytes/word-at a FRAME-RESET)) (frame-reset! a))
    (when (== 1 (bytes/word-at a SETTLE))
      (bytes/put-word! a SETTLE 0)
      (ch/settle! a)
      (ch/rouse! a))
    (step-waveforms! a)
    (when (pos? (bytes/word-at a DMC-START)) (dmc-start! a))
    (when (== 1 (bytes/word-at a CHANGED)) (mix! a signal))
    (add! a HELD 1)
    (let [phase (+ (bytes/word-at a PHASE) (bytes/word-at a SAMPLE-HZ))
          sample? (>= phase cpu-hz)]
      (bytes/put-word! a PHASE (if sample? (- phase cpu-hz) phase))
      (when sample?
        (finish-sample! a signal)
        (when (== 1 (bytes/word-at a RECORDING)) (keep-levels! a (.-waves apu))))
      (bytes/put-word! a DUE (cycles-until-due a))
      sample?)))

(defn tick!
  "Run one CPU cycle. Returns true if a sample is ready (see `sample`)."
  [^APU apu]
  (let [a (.-state apu)
        quiet (bytes/word-at a QUIET)]
    (if (< (inc quiet) (bytes/word-at a DUE))
      (do (bytes/put-word! a QUIET (inc quiet))
          false)
      (do (when (pos? quiet)
            (count-quiet! a quiet)
            (bytes/put-word! a QUIET 0))
          (eventful-cycle! apu)))))

;; ---------------------------------------------------------------------------
;; Looking and listening: for the Sound tab. None of this changes anything
;; the game can notice.

(defn mute!
  "Leave these channels (a set of `channel-ids`) out of the mix, and only
  these. They go on playing, unheard."
  [apu ids]
  (let [a (st apu)]
    (catch-up! a)
    (bytes/put-word! a MUTED (reduce bit-or 0 (map-indexed (fn [i id] (if (contains? ids id) (bit-shift-left 1 i) 0))
                                                           channel-ids)))
    (bytes/put-word! a CHANGED 1)))

(def ^:private settings
  "The numbers in `state` that say how we listen, not what the game did."
  [SAMPLE-HZ MUTED RECORDING WAVE-AT])

(defn restore!
  "Put a copy of an APU's `state` and `signal` arrays back into `apu`. How
  we're listening (the sample rate, muted channels, recording) stays as it
  is now."
  [apu state signal]
  (let [a (st apu)
        now (mapv #(bytes/word-at a %) settings)]
    (bytes/copy-into! a state 0)
    (bytes/copy-into! (:signal apu) signal 0)
    (when-not (= now (mapv #(bytes/word-at a %) settings))
      ;; the present signal, and when the next sample is due, may be wrong
      (catch-up! a)
      (bytes/put-word! a CHANGED 1)
      (doseq [[i v] (map vector settings now)] (bytes/put-word! a i v)))))

(defn sample-rate "How many samples a second `apu` makes." [apu]
  (bytes/word-at (st apu) SAMPLE-HZ))

(defn record-waves!
  "Start or stop keeping the channels' levels, for `wave`."
  [apu on?]
  (bytes/put-word! (st apu) RECORDING (if on? 1 0)))

(defn wave
  "The last `wave-size` levels of a channel, a vector, oldest first, one
  for each sample of sound: 0-15, or 0-127 for the DMC."
  [apu id]
  (let [from (* wave-size (count (take-while #(not= id %) channel-ids)))
        at (bytes/word-at (st apu) WAVE-AT)
        waves (:waves apu)]
    (mapv #(bytes/at waves (+ from (bit-and (+ at %) (dec wave-size)))) (range wave-size))))

(defn- pulse-info [a base]
  (let [period (bytes/word-at a (+ base ch/PERIOD))]
    {:playing? (and (ch/sounding? a base) (not (ch/out-of-range? a base)))
     :volume (ch/volume a base)
     :fading? (zero? (bytes/word-at a (+ base ch/FIXED)))
     :sliding? (and (== 1 (bytes/word-at a (+ base ch/SWEEP-ON))) (pos? (bytes/word-at a (+ base ch/SWEEP-SHIFT))))
     :duty (bytes/word-at a (+ base ch/DUTY))
     :hz (/ cpu-hz (* 16.0 (inc period)))}))

(defn channels
  "What each channel is doing, a map from its id. All have `:playing?` (is
  a note going, in a range it can play). The pulses, triangle and noise:

    :hz        how many waves a second; for the noise, random bits a second
    :volume    0-15 (not the triangle: it's always the same)
    :fading?   is that a fade, or fixed?
    :duty      0-3, a pulse's shape
    :sliding?  is a pulse's pitch being slid?
    :short?    is the noise using its short pattern, which has a pitch?

  The DMC: `:hz` (bits a second), `:level` (0-127), `:address` (of the
  sample's first byte), `:size` and `:to-go` (bytes)."
  [apu]
  (let [a (st apu)
        w #(bytes/word-at a %)]
    {:pulse-1 (pulse-info a ch/PULSE-1)
     :pulse-2 (pulse-info a ch/PULSE-2)
     :triangle {:playing? (and (ch/sounding? a ch/TRIANGLE) (pos? (w (+ ch/TRIANGLE ch/LINEAR))))
                :hz (/ cpu-hz (* 32.0 (inc (w (+ ch/TRIANGLE ch/PERIOD)))))}
     :noise {:playing? (ch/sounding? a ch/NOISE)
             :volume (ch/volume a ch/NOISE)
             :fading? (zero? (w (+ ch/NOISE ch/FIXED)))
             :short? (== 1 (w (+ ch/NOISE ch/SHORT)))
             :hz (/ cpu-hz (double (w (+ ch/NOISE ch/PERIOD))))}
     :dmc {:playing? (pos? (w DMC-TO-GO))
           :hz (/ cpu-hz (double (w DMC-PERIOD)))
           :level (w DMC-LEVEL)
           :address (w DMC-FROM)
           :size (w DMC-SIZE)
           :to-go (w DMC-TO-GO)}}))
