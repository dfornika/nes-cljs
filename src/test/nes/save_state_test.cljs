(ns nes.save-state-test
  "A restored console has to do exactly what the first one did: not only
  look the same, but carry on the same. So these play on for a while from
  a saved state, twice, and compare everything: the whole state, every
  picture and every sample of sound."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.apu.core :as apu]
            [nes.bytes :as bytes]
            [nes.cartridge :as cart]
            [nes.emulator :as emu]
            [nes.emulator.machine :as em]
            [nes.machine :as machine]
            [nes.sample-roms :as sample]
            [nes.save-state :as ss]))

(def ^:private fs (js/require "fs"))
(defn- file [f] (js/Uint8Array. (.readFileSync fs f)))

(defn- hold! [m buttons]
  (doseq [b emu/buttons] (machine/button! m 1 b (contains? buttons b))))

(defn- play!
  "Run `m` through `script` ([frames buttons] steps). Returns a number that
  depends on every pixel and every sample on the way, and their order."
  [m script]
  (let [h (volatile! 7)
        mix! (fn [n] (vreset! h (bit-or 0 (+ (js/Math.imul @h 31) n))))
        ^js pic (:picture (:ppu m))]
    (machine/set-sink! m (fn [v _] (mix! (js/Math.round (* v 1e9)))))
    (doseq [[n buttons] script]
      (hold! m buttons)
      (dotimes [_ n]
        (machine/frame! m)
        (dotimes [i (.-length pic)] (mix! (aget pic i)))))
    (machine/set-sink! m nil)
    @h))

(def ^:private script [[20 #{:right}] [10 #{:right :a}] [15 #{:left}] [5 #{:down :b}]])

(def ^:private games
  "One for each kind of cartridge, [name file how-to-get-going]. The MMC1's
  and MMC3's are test ROMs, saved while they're running."
  [["NROM" #(sample/rom "star-run") [[30 #{}] [5 #{:start}] [60 #{:right}]]]
   ["UxROM, tiles in RAM" #(file "resources/public/roms/240p/240pee.nes") [[90 #{}] [4 #{:down}] [4 #{}] [4 #{:a}] [20 #{}]]]
   ;; an NROM game is a CNROM one that never switches: only the header changes
   ["CNROM" #(let [f (sample/rom "star-run")] (aset f 6 (bit-or 0x30 (bit-and (aget f 6) 0x0F))) f)
    [[30 #{}] [5 #{:start}] [30 #{:right}]]]
   ;; and star-run as AxROM: one 32 KB bank, but one screen of background
   ["AxROM" #(let [f (sample/rom "star-run")] (aset f 6 (bit-or 0x70 (bit-and (aget f 6) 0x0F))) f)
    [[30 #{}] [5 #{:start}] [30 #{:right}]]]
   ;; and as GxROM, whose number has a high half too: one bank of each
   ["GxROM" #(let [f (sample/rom "star-run")]
               (aset f 6 (bit-or 0x20 (bit-and (aget f 6) 0x0F)))
               (aset f 7 (bit-or 0x40 (bit-and (aget f 7) 0x0F)))
               f)
    [[30 #{}] [5 #{:start}] [30 #{:right}]]]
   ;; and as MMC2: 32 KB of program is all in place, and the banks of tiles
   ;; are all bank 0, so it looks wrong, but it runs
   ["MMC2" #(let [f (sample/rom "star-run")] (aset f 6 (bit-or 0x90 (bit-and (aget f 6) 0x0F))) f)
    [[30 #{}] [5 #{:start}] [30 #{:right}]]]
   ["MMC1" #(file "test-roms/instr_misc/instr_misc.nes") [[40 #{}]]]
   ["MMC3" #(file "test-roms/mmc3_test_2/4-scanline_timing.nes") [[12 #{}]]]
   ["sampled sound" #(file "test-roms/apu_test/7-dmc_basics.nes") [[10 #{}]]]])

(deftest every-field-is-accounted-for
  (is (empty? (ss/unknown-keys (machine/create (sample/rom "hello"))))
      "a new field in nes.machine's :s belongs in one of nes.save-state's lists"))

(deftest restored-consoles-carry-on-the-same
  (doseq [[kind rom start] games]
    (testing kind
      (let [m (machine/create (rom))
            _ (play! m start)
            then (ss/save m)
            fork (ss/fork m)
            first-time (play! m script)
            after (ss/save m)]
        (is (seq (ss/differences then after)) "(it did do something)")
        (ss/restore! m then)
        (is (empty? (ss/differences then (ss/save m))) "back where it was")
        (is (= first-time (play! m script)) "the same pictures and sound, again")
        (is (empty? (ss/differences after (ss/save m))))
        (is (= first-time (play! fork script)) "and on the fork")
        (is (empty? (ss/differences after (ss/save fork))))))))

;; Some fields only matter now and then (a DMA half done, an MMC1 register
;; half written), so playing on may never miss one that isn't put back.
;; This does: it changes every number there is first.
(defn- other-than
  "A value that isn't `v`, of the same kind."
  [v]
  (cond (boolean? v) (not v)
        (keyword? v) (if (= v :horizontal) :vertical :horizontal)
        :else (+ v 1)))

(defn- scramble! [{:keys [cart cpu ram ppu apu ^js s]}]
  (doseq [^js a (concat [cpu ram (:state apu) (:signal apu)]
                        (vals (select-keys ppu [:regs :oam :palette :core :secondary :units]))
                        (vals (cart/writable cart)))]
    (dotimes [i (.-length a)]
      ;; but not how we're listening, which `restore!` leaves alone
      (when-not (and (identical? a (:state apu)) (#{apu/SAMPLE-HZ apu/MUTED apu/RECORDING apu/WAVE-AT} i))
        (aset a i (other-than (aget a i))))))
  (cart/set-mapper-state! cart (update-vals (cart/mapper-state cart) other-than))
  (doseq [k (js/Object.keys s) :let [v (aget s k)]]
    (when (and (or (number? v) (boolean? v)) (not (#{"watched" "irqCart"} k)))
      (aset s k (other-than v)))))

(deftest everything-is-put-back
  (doseq [[kind rom start] games]
    (testing kind
      (let [m (machine/create (rom))
            _ (play! m start)
            then (ss/save m)
            mapper (cart/mapper-state (:cart m))]
        (scramble! m)
        (is (or (not= kind "CNROM") (contains? mapper :chr-bank)))
        (is (every? (fn [[k v]] (not= v (k mapper))) (cart/mapper-state (:cart m))) "(all of it changed)")
        (ss/restore! m then)
        (is (empty? (ss/differences then (ss/save m))))))))

(deftest any-instruction-will-do
  (testing "saved partway through a picture, a DMA, an interrupt..."
    (doseq [[kind rom start] games]
      (testing kind
        (let [m (machine/create (rom))]
          (play! m start)
          ;; an odd number of instructions each time, to land all over the frame
          (dotimes [k 12]
            (dotimes [_ (+ 997 (* 131 k))] (machine/step! m false))
            (let [then (ss/save m {:picture? false})
                  other (ss/restore! (ss/fork m) then)
                  a (play! m [[2 #{:right}]])
                  b (play! other [[2 #{:right}]])]
              (is (= a b))
              (is (empty? (ss/differences (ss/save m) (ss/save other)))))))))))

(deftest forks-share-nothing
  (let [m (machine/create (sample/rom "star-run"))
        _ (play! m [[30 #{}]])
        then (ss/save m)
        f (ss/fork m)]
    (play! f [[30 #{:start}] [30 #{:right}]])
    (bytes/put! (cart/prg (:cart f)) 0 (bit-xor 0xFF (bytes/at (cart/prg (:cart m)) 0)))
    (is (empty? (ss/differences then (ss/save m))) "the first console hasn't moved")
    (is (not= (bytes/at (cart/prg (:cart f)) 0) (bytes/at (cart/prg (:cart m)) 0)) "each has its own ROM")))

(deftest states-share-what-is-the-same
  (let [m (machine/create (sample/rom "star-run"))
        _ (play! m [[30 #{}] [5 #{:start}]])
        states (vec (take 60 (iterate (fn [before]
                                        (hold! m #{:right})
                                        (machine/frame! m)
                                        (ss/save m {:since before :picture? false}))
                                      (ss/save m {:picture? false}))))
        one (ss/size [(first states)])]
    (is (< (ss/size states) (* 15 one)) "60 states in the room of 15")
    (testing "and each is still whole"
      (doseq [i [0 30 59]]
        (ss/restore! m (states i))
        (is (empty? (ss/differences (states i) (ss/save m))))))))

(deftest only-the-same-kind-of-cartridge
  (let [a (machine/create (sample/rom "hello"))
        b (machine/create (file "test-roms/mmc3_test_2/4-scanline_timing.nes"))
        before (ss/save b)]
    (is (thrown? ExceptionInfo (ss/restore! b (ss/save a))))
    (is (empty? (ss/differences before (ss/save b))) "left as it was")))

(deftest watching-stays-as-it-is
  (let [m (machine/create (sample/rom "star-run"))
        _ (play! m [[30 #{}]])
        then (ss/save m)]
    (machine/set-breakpoints! m [{:id 1 :kind :exec :addr (:pc (emu/cpu-state (em/->MachineEmulator #js {:m m}))) :enabled? true}])
    (ss/restore! m then)
    (is (= 1 (count (.-bps ^js (:s m)))))
    (is (some? (machine/frame! m)) "and still goes off")))

(deftest on-an-emulator
  (let [pictures (atom 0)
        e (em/create {:on-frame #(swap! pictures inc)})]
    (emu/load-rom! e (sample/rom "star-run"))
    (dotimes [_ 30] (emu/frame! e))
    (emu/button-down! e 1 :right)
    (let [then (emu/save-state e nil)
          frame (:frame (emu/ppu-state e))]
      (emu/button-up! e 1 :right)
      (emu/button-down! e 1 :a)
      (dotimes [_ 5] (emu/frame! e))
      (reset! pictures 0)
      (emu/restore-state! e then)
      (is (= frame (:frame (emu/ppu-state e))))
      (is (= 1 @pictures) "the old picture is shown")
      (is (= 1 (.-held1 ^js (:s (.-m ^js (:state e))))) "holding A, as the player is now")
      (let [f (emu/fork e)]
        (emu/frame! f)
        (is (= frame (:frame (emu/ppu-state e))))
        (is (= (inc frame) (:frame (emu/ppu-state f))))
        (is (= (vec (emu/rom-file e)) (vec (emu/rom-file f))))))))
