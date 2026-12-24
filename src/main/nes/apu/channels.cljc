(ns nes.apu.channels
  "The sound chip's four tone channels: two pulses, a triangle and a noise.
  (The fifth channel, which plays recorded samples, is in nes.apu.core,
  since it needs the CPU's bus.)

  Each channel is a waveform generator with a volume between 0 and 15,
  built from a few small counters:

    timer     counts CPU cycles down to 0, then moves the waveform on a
              step and starts again. What it starts from sets the pitch.
              (Ours stops while the channel is silent: see `rouse!`.)
    length    how much longer the note lasts. At 0 the channel is silent.
    envelope  (pulses, noise) a volume that fades from 15 to 0, or a fixed one
    linear    (triangle) a second, finer note length
    sweep     (pulses) slides the pitch up or down

  The timers are clocked by the CPU's clock. The others are clocked by the frame
  counter (nes.apu.core), about 240 times a second (`quarter-frame!`: the
  envelopes and the linear counter) or 120 (`half-frame!`: the lengths and
  the sweeps).

  See https://www.nesdev.org/wiki/APU.

  ## The state

  All the numbers are in one array of 32-bit words, `a`, shared with
  nes.apu.core. Each channel has a stretch of it: the channel's `base`
  (`PULSE-1` ...) plus a field (`LENGTH` ...) is an index."
  (:require [nes.bytes :as bytes]))

;; Where each channel's fields start in the array
(def ^:const PULSE-1 0)
(def ^:const PULSE-2 24)
(def ^:const TRIANGLE 48)
(def ^:const NOISE 72)
(def ^:const channels-size 96)

;; The fields every channel has
(def ^:const ENABLED 0)      ; 1 if it's on in $4015
(def ^:const TIMER 1)        ; CPU cycles until the next step of the waveform
(def ^:const PERIOD 2)       ; as the game wrote it (noise: in CPU cycles)
(def ^:const STEP 3)         ; where it is in its waveform
(def ^:const LENGTH 4)       ; the length counter
(def ^:const HALT 5)         ; 1 to stop the length counter (and loop the envelope)
(def ^:const NEW-HALT 6)     ; HALT and the length take effect a moment after
(def ^:const NEW-LENGTH 7)   ; they're written: see `settle!`
(def ^:const OLD-LENGTH 8)
;; pulses and noise
(def ^:const FADE-START 9)   ; 1 to start the fade again at the next clock
(def ^:const FADE-DIVIDER 10)
(def ^:const FADE 11)        ; the fading volume, 15 to 0
(def ^:const VOLUME 12)      ; the fixed volume, or how slowly to fade
(def ^:const FIXED 13)       ; 1 for the fixed volume
;; pulses
(def ^:const DUTY 14)        ; which of the four pulse shapes
(def ^:const SWEEP-ON 15)
(def ^:const SWEEP-PERIOD 16)
(def ^:const SWEEP-UP 17)    ; 1 to raise the pitch (a shorter period)
(def ^:const SWEEP-SHIFT 18)
(def ^:const SWEEP-DIVIDER 19)
(def ^:const SWEEP-RELOAD 20)
;; triangle (which has no volume, so these can share the envelope's places)
(def ^:const LINEAR 9)       ; the linear counter
(def ^:const LINEAR-FROM 10) ; what it starts from
(def ^:const LINEAR-RELOAD 11)
;; noise
(def ^:const SHORT 14)       ; 1 for the short, metallic-sounding pattern

(def lengths
  "The note lengths a game can choose from, in half frames (1/120 s): the
  top 5 bits of the channel's last register pick one."
  (bytes/from [10 254 20 2 40 4 80 6 160 8 60 10 14 12 26 14
               12 16 24 18 48 20 96 22 192 24 72 26 16 28 32 30]))

(def ^:private duties
  "The four pulse shapes, 8 steps each: high an eighth of the time, a
  quarter, a half, and three quarters."
  (bytes/from [0 1 0 0 0 0 0 0
               0 1 1 0 0 0 0 0
               0 1 1 1 1 0 0 0
               1 0 0 1 1 1 1 1]))

(def ^:private triangle-steps
  "The triangle's 32 steps: down, then up."
  (bytes/from (concat (range 15 -1 -1) (range 16))))

(def noise-periods
  "The noise channel's 16 speeds, in CPU cycles per step."
  [4 8 16 32 64 96 128 160 202 254 380 508 762 1016 2034 4068])

;; ---------------------------------------------------------------------------
;; Length counters
;;
;; When a game writes a length (or the halt bit) in the very cycle the
;; frame counter clocks the lengths, the clock comes first and sees the old
;; values; and a new length is lost if the clock changed the old one. So
;; writes go into NEW-LENGTH and NEW-HALT, and `settle!` puts them in place
;; at the end of the cycle.

(defn- write-length!
  "The last register of a channel: its top 5 bits choose the note's length."
  [a base value]
  (when (== 1 (bytes/word-at a (+ base ENABLED)))
    (bytes/put-word! a (+ base NEW-LENGTH) (bytes/at lengths (bit-shift-right value 3)))
    (bytes/put-word! a (+ base OLD-LENGTH) (bytes/word-at a (+ base LENGTH)))))

(defn- settle-channel! [a base]
  (let [new-length (bytes/word-at a (+ base NEW-LENGTH))]
    (when (pos? new-length)
      (when (== (bytes/word-at a (+ base LENGTH)) (bytes/word-at a (+ base OLD-LENGTH)))
        (bytes/put-word! a (+ base LENGTH) new-length))
      (bytes/put-word! a (+ base NEW-LENGTH) 0)))
  (bytes/put-word! a (+ base HALT) (bytes/word-at a (+ base NEW-HALT))))

(defn settle!
  "Put the lengths and halt bits written in this cycle in place."
  [a]
  (settle-channel! a PULSE-1)
  (settle-channel! a PULSE-2)
  (settle-channel! a TRIANGLE)
  (settle-channel! a NOISE))

(defn- clock-length! [a base]
  (let [n (bytes/word-at a (+ base LENGTH))]
    (when (and (pos? n) (zero? (bytes/word-at a (+ base HALT))))
      (bytes/put-word! a (+ base LENGTH) (dec n)))))

(defn enable!
  "Turn a channel on or off ($4015). Off ends its note at once."
  [a base on?]
  (bytes/put-word! a (+ base ENABLED) (if on? 1 0))
  (when-not on?
    (bytes/put-word! a (+ base LENGTH) 0)
    (bytes/put-word! a (+ base NEW-LENGTH) 0)))

(defn sounding?
  "Is the channel's note still going (its bit in $4015)?"
  [a base]
  (pos? (bytes/word-at a (+ base LENGTH))))

;; ---------------------------------------------------------------------------
;; Envelopes

(defn- write-envelope!
  "The first register of a pulse or the noise: --HF VVVV."
  [a base value]
  (bytes/put-word! a (+ base NEW-HALT) (bit-and (bit-shift-right value 5) 1))
  (bytes/put-word! a (+ base FIXED) (bit-and (bit-shift-right value 4) 1))
  (bytes/put-word! a (+ base VOLUME) (bit-and value 0x0F)))

(defn- clock-envelope! [a base]
  (cond
    (== 1 (bytes/word-at a (+ base FADE-START)))
    (do (bytes/put-word! a (+ base FADE-START) 0)
        (bytes/put-word! a (+ base FADE) 15)
        (bytes/put-word! a (+ base FADE-DIVIDER) (bytes/word-at a (+ base VOLUME))))

    (pos? (bytes/word-at a (+ base FADE-DIVIDER)))
    (bytes/put-word! a (+ base FADE-DIVIDER) (dec (bytes/word-at a (+ base FADE-DIVIDER))))

    :else
    (let [fade (bytes/word-at a (+ base FADE))]
      (bytes/put-word! a (+ base FADE-DIVIDER) (bytes/word-at a (+ base VOLUME)))
      (cond
        (pos? fade) (bytes/put-word! a (+ base FADE) (dec fade))
        (== 1 (bytes/word-at a (+ base HALT))) (bytes/put-word! a (+ base FADE) 15)))))

(defn volume
  "The volume of a pulse or the noise now, 0-15: fixed, or fading."
  [a base]
  (if (== 1 (bytes/word-at a (+ base FIXED)))
    (bytes/word-at a (+ base VOLUME))
    (bytes/word-at a (+ base FADE))))

;; ---------------------------------------------------------------------------
;; Pulses

(defn- sweep-target
  "The period the sweep unit is heading for. The two pulses subtract
  differently: the first one ends up 1 lower."
  [a base]
  (let [period (bytes/word-at a (+ base PERIOD))
        change (bit-shift-right period (bytes/word-at a (+ base SWEEP-SHIFT)))]
    (if (== 1 (bytes/word-at a (+ base SWEEP-UP)))
      (max 0 (- period change (if (== base PULSE-1) 1 0)))
      (+ period change))))

(defn out-of-range?
  "Is the pulse silenced by its pitch: too high, or on its way too low?
  (Even with the sweep turned off.)"
  [a base]
  (or (< (bytes/word-at a (+ base PERIOD)) 8)
      (> (sweep-target a base) 0x7FF)))

(defn- clock-sweep! [a base]
  (let [divider (bytes/word-at a (+ base SWEEP-DIVIDER))]
    (when (and (zero? divider)
               (== 1 (bytes/word-at a (+ base SWEEP-ON)))
               (pos? (bytes/word-at a (+ base SWEEP-SHIFT)))
               (not (out-of-range? a base)))
      (bytes/put-word! a (+ base PERIOD) (sweep-target a base)))
    (if (or (zero? divider) (== 1 (bytes/word-at a (+ base SWEEP-RELOAD))))
      (do (bytes/put-word! a (+ base SWEEP-DIVIDER) (bytes/word-at a (+ base SWEEP-PERIOD)))
          (bytes/put-word! a (+ base SWEEP-RELOAD) 0))
      (bytes/put-word! a (+ base SWEEP-DIVIDER) (dec divider)))))

(defn write-pulse!
  "The CPU wrote `value` to register `n` (0-3) of the pulse at `base`:

    0  DDHF VVVV  shape, halt, fixed volume, volume
    1  EPPP USSS  sweep: on, how often, up?, how far
    2  TTTT TTTT  the period's low 8 bits
    3  LLLL LTTT  note length, the period's high 3 bits; restarts the note"
  [a base n value]
  (case (int n)
    0 (do (bytes/put-word! a (+ base DUTY) (bit-shift-right value 6))
          (write-envelope! a base value))
    1 (do (bytes/put-word! a (+ base SWEEP-ON) (bit-shift-right value 7))
          (bytes/put-word! a (+ base SWEEP-PERIOD) (bit-and (bit-shift-right value 4) 7))
          (bytes/put-word! a (+ base SWEEP-UP) (bit-and (bit-shift-right value 3) 1))
          (bytes/put-word! a (+ base SWEEP-SHIFT) (bit-and value 7))
          (bytes/put-word! a (+ base SWEEP-RELOAD) 1))
    2 (bytes/put-word! a (+ base PERIOD) (bit-or (bit-and (bytes/word-at a (+ base PERIOD)) 0x700) value))
    3 (do (bytes/put-word! a (+ base PERIOD) (bit-or (bit-and (bytes/word-at a (+ base PERIOD)) 0xFF)
                                                     (bit-shift-left (bit-and value 7) 8)))
          (bytes/put-word! a (+ base STEP) 0)
          (bytes/put-word! a (+ base FADE-START) 1)
          (write-length! a base value))))

(defn pulse-level
  "What the pulse at `base` is putting out now, 0-15."
  [a base]
  (if (or (zero? (bytes/word-at a (+ base LENGTH)))
          (zero? (bytes/at duties (+ (* 8 (bytes/word-at a (+ base DUTY))) (bytes/word-at a (+ base STEP)))))
          (out-of-range? a base))
    0
    (volume a base)))

(defn step-pulse!
  "The pulse's timer ran out: the next of its 8 steps. (Its timer counts
  every second CPU cycle, so its period is twice what's written.)"
  [a base]
  (bytes/put-word! a (+ base TIMER) (inc (* 2 (bytes/word-at a (+ base PERIOD)))))
  (bytes/put-word! a (+ base STEP) (bit-and (inc (bytes/word-at a (+ base STEP))) 7)))

;; ---------------------------------------------------------------------------
;; Triangle

(defn write-triangle!
  "The CPU wrote `value` to register `n` (0-3) of the triangle:

    0  HRRR RRRR  halt, the linear counter's start
    2  TTTT TTTT  the period's low 8 bits
    3  LLLL LTTT  note length, the period's high 3 bits; restarts the note"
  [a n value]
  (let [base TRIANGLE]
    (case (int n)
      0 (do (bytes/put-word! a (+ base NEW-HALT) (bit-shift-right value 7))
            (bytes/put-word! a (+ base LINEAR-FROM) (bit-and value 0x7F)))
      1 nil
      2 (bytes/put-word! a (+ base PERIOD) (bit-or (bit-and (bytes/word-at a (+ base PERIOD)) 0x700) value))
      3 (do (bytes/put-word! a (+ base PERIOD) (bit-or (bit-and (bytes/word-at a (+ base PERIOD)) 0xFF)
                                                       (bit-shift-left (bit-and value 7) 8)))
            (bytes/put-word! a (+ base LINEAR-RELOAD) 1)
            (write-length! a base value)))))

(defn- clock-linear! [a]
  (let [base TRIANGLE
        n (bytes/word-at a (+ base LINEAR))]
    (if (== 1 (bytes/word-at a (+ base LINEAR-RELOAD)))
      (bytes/put-word! a (+ base LINEAR) (bytes/word-at a (+ base LINEAR-FROM)))
      (when (pos? n) (bytes/put-word! a (+ base LINEAR) (dec n))))
    (when (zero? (bytes/word-at a (+ base HALT)))
      (bytes/put-word! a (+ base LINEAR-RELOAD) 0))))

(defn triangle-level
  "What the triangle is putting out now, 0-15. It has no volume control,
  and when its note ends it stays at the level it was on."
  [a]
  (bytes/at triangle-steps (bytes/word-at a (+ TRIANGLE STEP))))

(defn step-triangle!
  "The triangle's timer ran out: the next of its 32 steps, if both of its
  counters are still going. Returns true if it moved."
  [a]
  (let [base TRIANGLE]
    (bytes/put-word! a (+ base TIMER) (bytes/word-at a (+ base PERIOD)))
    (when (and (pos? (bytes/word-at a (+ base LENGTH)))
               (pos? (bytes/word-at a (+ base LINEAR))))
      (bytes/put-word! a (+ base STEP) (bit-and (inc (bytes/word-at a (+ base STEP))) 31))
      true)))

;; ---------------------------------------------------------------------------
;; Noise

(defn write-noise!
  "The CPU wrote `value` to register `n` (0-3) of the noise:

    0  --HF VVVV  halt, fixed volume, volume
    2  M--- PPPP  the short pattern?, speed
    3  LLLL L---  note length; restarts the note"
  [a n value]
  (let [base NOISE]
    (case (int n)
      0 (write-envelope! a base value)
      1 nil
      2 (do (bytes/put-word! a (+ base SHORT) (bit-shift-right value 7))
            (bytes/put-word! a (+ base PERIOD) (nth noise-periods (bit-and value 0x0F))))
      3 (do (bytes/put-word! a (+ base FADE-START) 1)
            (write-length! a base value)))))

(defn noise-level
  "What the noise is putting out now, 0-15."
  [a]
  (if (or (zero? (bytes/word-at a (+ NOISE LENGTH)))
          (== 1 (bit-and 1 (bytes/word-at a (+ NOISE STEP)))))
    0
    (volume a NOISE)))

(defn next-noise
  "The noise's 15-bit shift register, a step on. It makes a pattern that
  repeats after 32,767 steps, or 93 (or 31) if `short?`: the bit shifted
  in is the exclusive or of the bottom bit and another."
  [bits short?]
  (let [feedback (bit-and 1 (bit-xor bits (bit-shift-right bits (if short? 6 1))))]
    (bit-or (bit-shift-right bits 1) (bit-shift-left feedback 14))))

(defn step-noise!
  "The noise's timer ran out: the next bit of the pattern."
  [a]
  (let [base NOISE]
    (bytes/put-word! a (+ base TIMER) (dec (bytes/word-at a (+ base PERIOD))))
    (bytes/put-word! a (+ base STEP)
                     (next-noise (bytes/word-at a (+ base STEP)) (== 1 (bytes/word-at a (+ base SHORT)))))))

;; ---------------------------------------------------------------------------
;; All together

(defn power-on!
  "The channels' state at power on, in `a` (all zeros otherwise)."
  [a]
  (bytes/put-word! a (+ NOISE STEP) 1)
  ;; start the triangle at the bottom of its wave, so power on doesn't pop
  (bytes/put-word! a (+ TRIANGLE STEP) 16)
  (bytes/put-word! a (+ NOISE PERIOD) (first noise-periods)))

(def ^:const asleep
  "The timer of a channel that can't be heard. Its waveform needn't move
  until something changes, and a sleeping channel costs nothing."
  0x3FFFFFFF)

(defn- can-sound?
  [a base]
  (and (pos? (bytes/word-at a (+ base LENGTH)))
       (cond
         (== base TRIANGLE) (pos? (bytes/word-at a (+ base LINEAR)))
         (== base NOISE) true
         :else (>= (bytes/word-at a (+ base PERIOD)) 8))))

(defn- rouse-channel! [a base]
  (let [timer (bytes/word-at a (+ base TIMER))]
    (if (can-sound? a base)
      (when (== timer asleep) (bytes/put-word! a (+ base TIMER) (bytes/word-at a (+ base PERIOD))))
      (when-not (== timer asleep) (bytes/put-word! a (+ base TIMER) asleep)))))

(defn rouse!
  "The channels' settings or counters changed: wake the ones that can now
  be heard, and put the ones that can't to sleep."
  [a]
  (rouse-channel! a PULSE-1)
  (rouse-channel! a PULSE-2)
  (rouse-channel! a TRIANGLE)
  (rouse-channel! a NOISE))

(defn quarter-frame!
  "240 times a second: the envelopes, and the triangle's linear counter."
  [a]
  (clock-envelope! a PULSE-1)
  (clock-envelope! a PULSE-2)
  (clock-envelope! a NOISE)
  (clock-linear! a))

(defn half-frame!
  "120 times a second: the note lengths and the sweeps."
  [a]
  (clock-length! a PULSE-1)
  (clock-length! a PULSE-2)
  (clock-length! a TRIANGLE)
  (clock-length! a NOISE)
  (clock-sweep! a PULSE-1)
  (clock-sweep! a PULSE-2))
