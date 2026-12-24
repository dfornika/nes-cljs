(ns nes.apu.core-test
  "The sound chip by itself: the right notes, volumes and lengths. (Its
  timing as a game sees it, to the CPU cycle, is checked by blargg's test
  ROMs: nes.rom-suite.)"
  (:require [clojure.test :refer [deftest is testing]]
            [nes.apu.channels :as ch]
            [nes.apu.core :as apu]
            [nes.bytes :as bytes]))

(defn- chip
  "A sound chip with these registers written, in order: [addr value] ..."
  [& writes]
  (let [a (apu/create 48000 0)]
    (doseq [[addr value] writes] (apu/write! a addr value))
    a))

(defn- run-for! [a cycles] (dotimes [_ cycles] (apu/tick! a)) a)

(defn- trace
  "`channel`'s level (see apu/levels) every `every` cycles, `n` times."
  [a channel every n]
  (vec (repeatedly n (fn [] (run-for! a every) (channel (apu/levels a))))))

(defn- rises
  "How many times a trace goes up from 0."
  [levels]
  (count (filter (fn [[x y]] (and (zero? x) (pos? y))) (partition 2 1 levels))))

(def ^:private ms-100 (quot apu/cpu-hz 10))

(deftest pulse-pitch-and-shape
  (testing "period 253 is concert A: 1789773 / (16 x 254) = 440.4 Hz"
    (let [levels (trace (chip [0x4015 1] [0x4000 0xBF] [0x4002 253] [0x4003 0x08])
                        :pulse-1 32 (quot ms-100 32))]
      (is (<= 43 (rises levels) 45))
      (is (= #{0 15} (set levels)))))
  (testing "the four shapes are high 1/8, 1/4, 1/2 and 3/4 of the time"
    (doseq [[duty eighths] [[0 1] [1 2] [2 4] [3 6]]]
      (let [a (chip [0x4015 2] [0x4004 (+ 0x3F (* 64 duty))] [0x4006 99] [0x4007 0x08])
            one-step 200]
        (is (= eighths (count (filter pos? (trace a :pulse-2 one-step 8)))) (str "duty " duty)))))
  (testing "too high to hear: silent"
    (is (= #{0} (set (trace (chip [0x4015 1] [0x4000 0xBF] [0x4002 7] [0x4003 0x08]) :pulse-1 7 1000))))))

(deftest triangle-pitch
  (testing "an octave lower than a pulse with the same period: 220.2 Hz"
    (let [levels (trace (chip [0x4015 4] [0x4008 0xFF] [0x400A 253] [0x400B 0x08])
                        :triangle 32 (quot (* 2 ms-100) 32))]
      ;; the first ripple waits for the linear counter
      (is (<= 42 (rises levels) 45))
      (is (= (set (range 16)) (set levels)) "all 16 levels"))))

(deftest noise-patterns
  (let [length (fn [short?]
                 (loop [bits (ch/next-noise 1 short?), n 1]
                   (if (= bits 1) n (recur (ch/next-noise bits short?) (inc n)))))]
    (is (= 32767 (length false)))
    (is (= 93 (length true)))))

(deftest fading
  (let [a (chip [0x4015 1] [0x4000 0x80] [0x4001 0x08] [0x4002 253] [0x4003 0x08])
        ;; the loudest it gets in each quarter frame
        quarters (vec (repeatedly 18 #(apply max (trace a :pulse-1 71 105))))]
    (is (= 15 (apply max quarters)))
    (is (apply >= (drop 1 quarters)) "fades")
    (is (zero? (peek quarters)) "to nothing")))

(deftest note-lengths
  (testing "length 3 is 2 half frames, and 0 is 10"
    (doseq [[code half-frames] [[3 2] [0 10]]]
      (let [a (chip [0x4017 0x40] [0x4015 1] [0x4000 0x1F] [0x4002 253] [0x4003 (* 8 code)])]
        (run-for! a (- (* 14915 half-frames) 100))
        (is (= 1 (apu/status a)) "still going")
        (run-for! a 200)
        (is (= 0 (apu/status a)) "over")
        (is (zero? (:pulse-1 (apu/levels a)))))))
  (testing "a channel that's off takes no notes, and turning one off ends its note"
    (let [a (chip [0x4015 0] [0x4003 0x08])]
      (is (= 0 (apu/status (run-for! a 1))))
      (doseq [[r v] [[0x4015 1] [0x4003 0x08]]] (apu/write! a r v))
      (is (= 1 (apu/status (run-for! a 1))))
      (apu/write! a 0x4015 0)
      (is (= 0 (apu/status a))))))

(deftest sweeping
  (let [pitch (fn [a] (rises (trace a :pulse-1 32 (quot ms-100 64))))
        up (chip [0x4015 1] [0x4000 0xBF] [0x4001 0x8A] [0x4002 0xFF] [0x4003 0x0A])
        down (chip [0x4015 1] [0x4000 0xBF] [0x4001 0x82] [0x4002 0xFF] [0x4003 0x0A])]
    (is (< (pitch up) (pitch up)) "slides up")
    (run-for! down (* 5 ms-100))
    (is (= #{0} (set (trace down :pulse-1 32 1000))) "slides down until it's out of range"))
  (testing "up by half each half frame; pulse 1 goes 1 further than pulse 2"
    (doseq [[reg base expected] [[0x4000 ch/PULSE-1 [1024 511 255 127]]
                                 [0x4004 ch/PULSE-2 [1024 512 256 128]]]]
      (let [a (chip [0x4017 0x40] [0x4015 3] [reg 0xBF] [(+ reg 1) 0x89] [(+ reg 2) 0x00] [(+ reg 3) 0x0C])
            period #(bytes/word-at (:state a) (+ base ch/PERIOD))]
        (is (= expected (into [(period)] (repeatedly 3 #(do (run-for! a 14920) (period))))))))))

(deftest the-frame-interrupt
  (let [a (run-for! (chip [0x4017 0x00]) 30000)]
    (is (apu/irq? a))
    (is (= 0x40 (apu/read-status! a)))
    (is (not (apu/irq? a)) "reading $4015 clears it"))
  (doseq [mode [0x40 0x80 0xC0]]
    (is (not (apu/irq? (run-for! (chip [0x4017 mode]) 80000))) "not in the other modes")))

(defn- play-sample
  "Run for `n` cycles, giving the DMC `byte` whenever it asks. Returns the
  addresses it asked for."
  [a byte n]
  (loop [n n, asked []]
    (cond
      (apu/dma-wanted? a) (let [addr (apu/dma-address a)] (apu/dma-done! a byte) (recur n (conj asked addr)))
      (pos? n) (do (apu/tick! a) (recur (dec n) asked))
      :else asked)))

(deftest samples
  (testing "17 bytes from $C040, all 1s: the level climbs to the top, then an interrupt"
    (let [a (chip [0x4010 0x8F] [0x4011 0] [0x4012 1] [0x4013 1] [0x4015 0x10])]
      (is (= 0x10 (bit-and 0x10 (apu/status a))) "playing")
      (is (= (range 0xC040 0xC051) (play-sample a 0xFF (* 54 8 20))))
      (is (= 126 (:dmc (apu/levels a))))
      (is (apu/irq? a))
      (is (= 0x80 (apu/status a)))
      (apu/write! a 0x4015 0)
      (is (not (apu/irq? a)))))
  (testing "all 0s: down to the bottom, and looping"
    (let [a (chip [0x4010 0x4F] [0x4011 64] [0x4012 0] [0x4013 0] [0x4015 0x10])]
      (is (= #{0xC000} (set (play-sample a 0 (* 54 8 10)))))
      (is (= 0 (:dmc (apu/levels a))))
      (is (= 0x10 (apu/status a)) "never ends")
      (is (not (apu/irq? a))))))

(deftest looking-and-listening
  (let [notes [[0x4015 0x0F] [0x4000 0xB7] [0x4002 253] [0x4003 0x08]
               [0x4008 0xFF] [0x400A 253] [0x400B 0x08]]
        sound (fn [a] (loop [n 100000, out []]
                        (if (pos? n) (recur (dec n) (if (apu/tick! a) (conj out (apu/sample a)) out)) out)))
        a (apply chip notes)]
    (apu/record-waves! a true)
    (sound a)
    (testing "what the channels are doing"
      (let [{:keys [pulse-1 pulse-2 triangle noise dmc]} (apu/channels a)]
        (is (= [true 7 2 false] ((juxt :playing? :volume :duty :fading?) pulse-1)))
        (is (< 440 (:hz pulse-1) 441))
        (is (:playing? triangle))
        (is (< 220 (:hz triangle) 221))
        (is (= [false false false] (map :playing? [pulse-2 noise dmc])))))
    (testing "their waves"
      (is (= apu/wave-size (count (apu/wave a :pulse-1))))
      (is (= #{0 7} (set (apu/wave a :pulse-1))))
      ;; 43 ms of 440 Hz
      (is (<= 18 (rises (apu/wave a :pulse-1)) 19))
      (is (= #{0} (set (apu/wave a :noise)))))
    (testing "muting: only the sound changes"
      (let [b (apply chip notes), silent (apply chip notes)]
        (apu/mute! b #{:triangle})
        (sound b)
        (is (= (apu/levels a) (apu/levels b)))
        (is (= (apu/status a) (apu/status b)))
        (is (= #{0.0 (apu/mix 7 0 0 0 0)}
               (set (filter #{0.0 (apu/mix 7 0 0 0 0)} (sound b)))) "just the pulse")
        (apu/mute! silent (set apu/channel-ids))
        (is (every? zero? (rest (sound silent))))))))

(deftest mixing
  (is (= 0.0 (apu/mix 0 0 0 0 0)))
  (is (< 0.99 (apu/mix 15 15 15 15 127) 1.01) "everything at its loudest")
  (is (< (apu/mix 15 15 0 0 0) (* 2 (apu/mix 15 0 0 0 0))) "loud channels squash each other"))

(deftest sound-out
  (testing "48,000 samples a second, each the average of its cycles"
    (let [a (chip [0x4011 100])
          level (apu/mix 0 0 0 0 100)
          samples (loop [n 0, out []]
                    (if (< n ms-100)
                      (recur (inc n) (if (apu/tick! a) (conj out (apu/sample a)) out))
                      out))]
      (is (<= 4799 (count samples) 4800))
      (is (every? #(< (abs (- level %)) 1e-9) (rest samples))))))
