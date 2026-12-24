(ns nes.inspect.sound
  "Making sense of the sound chip's channels (see nes.apu.core/channels):
  which note a frequency is, and a steady view of a waveform.")

(def ^:private note-names ["C" "C#" "D" "D#" "E" "F" "F#" "G" "G#" "A" "A#" "B"])

(defn- log2 [x]
  #?(:clj (/ (Math/log x) (Math/log 2)) :cljs (js/Math.log2 x)))

(defn note
  "The note nearest to `hz`: {:name \"A4\" :cents n}, where `:cents` is how
  far off it is, in hundredths of a semitone (-50 to 50). A4 is 440 Hz, and
  C4 is middle C. The NES can only divide its clock by whole numbers, so
  its notes are rarely exact, and high ones least of all."
  [hz]
  (let [semitones (+ 69 (* 12 (log2 (/ hz 440.0))))      ; 69 is A4, as MIDI counts
        n (long (Math/floor (+ 0.5 semitones)))]
    {:name (str (nth note-names (mod n 12)) (dec (quot n 12)))
     :cents (long (Math/floor (+ 0.5 (* 100 (- semitones n)))))}))

(defn steady-window
  "`n` levels from `wave` (a vector, oldest first), starting where the wave
  rises through its middle, as late as possible. Without this, each look
  would start somewhere else in the wave, and the picture would jump about.
  (An oscilloscope calls it a trigger.) The last `n` if it never rises."
  [wave n]
  (let [latest (- (count wave) n)
        middle (/ (+ (reduce min wave) (reduce max wave)) 2)
        rises? (fn [i] (and (<= (nth wave (dec i)) middle) (> (nth wave i) middle)))
        start (or (first (filter rises? (range latest 0 -1))) latest)]
    (subvec wave start (+ start n))))
