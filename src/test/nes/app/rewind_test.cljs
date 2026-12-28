(ns nes.app.rewind-test
  "Going back has to show exactly what was on the screen then, and leave
  the console exactly as it was."
  (:require [cljs.test :refer [deftest is testing use-fixtures]]
            [nes.app.rewind :as rewind]
            [nes.emulator :as emu]
            [nes.emulator.jsnes :as jsnes]
            [nes.emulator.machine :as machine]
            [nes.sample-roms :as sample]
            [nes.save-state :as save-state]))

(use-fixtures :each {:before rewind/clear! :after rewind/clear!})

(def ^:private fs (js/require "fs"))

(defn- hash-of [^js pixels]
  (let [h (volatile! 7)]
    (dotimes [i (.-length pixels)] (vreset! h (bit-or 0 (+ (js/Math.imul @h 31) (aget pixels i)))))
    @h))

(defn- playing
  "An emulator running `rom`, with a log (an atom) of what each frame looked
  like: {frame [picture-hash state]}."
  [rom]
  (let [picture (atom nil)
        e (machine/create {:on-frame #(reset! picture (hash-of %))})]
    (emu/load-rom! e rom)
    {:e e :picture picture :log (atom {})}))

(defn- frame-of [e] (:frame (emu/ppu-state e)))

(defn- play! [{:keys [e picture log]} n & buttons]
  (doseq [b buttons] (emu/button-down! e 1 b))
  (dotimes [_ n]
    (emu/frame! e)
    (rewind/remember! e)
    (swap! log assoc (frame-of e) [@picture (emu/save-state e {:picture? false})]))
  (doseq [b buttons] (emu/button-up! e 1 b)))

(defn- go!
  "Move, and return the hash of what was shown (nil if nowhere to go)."
  [{:keys [e]} n]
  (let [shown (atom nil)]
    (when (rewind/move! e n #(reset! shown (hash-of %)) nil)
      @shown)))

(defn- as-it-was?
  "Is the console as it was at the frame it says it's at? (Except for which
  buttons are held: those are the player's, now.)"
  [{:keys [e log]}]
  (empty? (disj (save-state/differences (second (@log (frame-of e))) (emu/save-state e nil))
                [:console "held1"])))

(deftest back-and-forward
  (doseq [[kind rom] [["tiles in ROM" (sample/rom "star-run")]
                      ["tiles in RAM, and banks" (js/Uint8Array. (.readFileSync fs "resources/public/roms/240p/240pee.nes"))]]]
    (testing kind
      (rewind/clear!)
      (let [{:keys [e log] :as p} (playing rom)]
        (play! p 40)
        (play! p 5 :start)
        (play! p 60 :right)
        (play! p 20 :right :a)
        (let [end (frame-of e)]
          (doseq [n [-1 -1 -7 -30 3 1 -50 20 70]
                  :let [shown (go! p n)]]
            (is (= shown (first (@log (frame-of e)))) (str "the picture that was there, after moving " n))
            (is (as-it-was? p)))
          (is (= end (frame-of e)) "forward stops at the last frame played")
          (is (nil? (go! p 1)) "with nowhere further to go")
          (go! p -10000)
          (is (as-it-was? p))
          (is (= (first (@log (frame-of e))) (do (go! p 1) (go! p -1))))
          (is (nil? (go! p -1)) "nor before the first"))))))

(deftest playing-on
  (let [{:keys [e] :as p} (playing (sample/rom "star-run"))]
    (play! p 40)
    (play! p 5 :start)
    (play! p 60 :right)
    (go! p -30)
    (is (= 30 (rewind/frames-back)))
    (let [from (frame-of e)]
      (play! p 10 :left)
      (is (= (+ from 10) (frame-of e)))
      (is (= 0 (rewind/frames-back)))
      (is (nil? (go! p 1)) "what came after is gone")
      (doseq [n [-1 -8 -5]]
        (is (= (go! p n) (first ((deref (:log p)) (frame-of e)))) "across the place it went back to")))))

(deftest partway-through-a-frame
  (let [{:keys [e] :as p} (playing (sample/rom "star-run"))]
    (play! p 40)
    (let [at (frame-of e)]
      (dotimes [_ 100] (emu/step-instruction! e))
      (is (nil? (go! p 1)) "there's nothing after it yet")
      (go! p -1)
      (is (= at (frame-of e)) "back to the frame it was partway from")
      (is (as-it-was? p)))))

(deftest changes-by-hand
  (let [{:keys [e] :as p} (playing (sample/rom "star-run"))]
    (play! p 40)
    (emu/press-reset! e)
    (rewind/jumped!)
    (play! p 20)
    (doseq [n [-19 -1 1 3]]
      (is (= (go! p n) (first ((deref (:log p)) (frame-of e)))) "either side of a reset"))))

(deftest nothing-else-notices
  (let [{:keys [e] :as p} (playing (sample/rom "star-run"))
        samples (atom 0)]
    (play! p 40)
    (emu/set-audio-sink! e (fn [_ _] (swap! samples inc)))
    (emu/set-breakpoints! e [{:id 1 :kind :exec :addr (:pc (emu/cpu-state e)) :enabled? true}])
    (emu/button-down! e 1 :left)
    (is (some? (go! p -5)) "breakpoints don't go off")
    (is (= 0 @samples) "and there's no sound")
    (is (some? (emu/frame! e)) "but they still do when it plays on")
    (is (pos? @samples))))

(deftest only-so-much-is-kept
  (with-redefs [rewind/frames-kept 50]
    (let [{:keys [e] :as p} (playing (sample/rom "star-run"))]
      (play! p 120)
      (go! p -1000)
      (is (= 48 (rewind/frames-back)) "the oldest has no picture, nor anything to make it from")
      (is (as-it-was? p)))))

(deftest some-things-stay
  ;; $07F0 is RAM this game never touches
  (let [{:keys [e] :as p} (playing (sample/rom "star-run"))
        spare 0x07F0
        go-keeping! (fn [n] (let [shown (atom nil)
                                  value (emu/cpu-peek e spare)]
                              (when (rewind/move! e n #(reset! shown (hash-of %))
                                                  {:kept (fn [] [[spare value]])
                                                   :before-frame! (fn [hidden _] (emu/cpu-poke! hidden spare value))
                                                   :frames 0})
                                @shown)))]
    (play! p 40)
    (play! p 5 :start)
    (play! p 30 :right)
    (emu/cpu-poke! e spare 99)
    (rewind/jumped!)
    (play! p 30 :right)
    (testing "what's kept stays, and the rest goes back"
      (is (= (go-keeping! -40) (first (@(:log p) (frame-of e)))) "(this byte makes no difference to the picture)")
      (is (= 99 (emu/cpu-peek e spare)))
      (emu/cpu-poke! e spare 0)
      (is (as-it-was? p)))
    (testing "the history isn't changed by looking"
      (emu/cpu-poke! e spare 99)
      (go! p -1)
      (is (= 0 (emu/cpu-peek e spare))))
    (testing "but it is by playing on"
      (go! p 1000)
      (is (= 99 (emu/cpu-peek e spare)))
      (go-keeping! -40)
      (let [at (frame-of e)]
        (play! p 10)
        (go! p (- at (frame-of e)))
        (is (= at (frame-of e)))
        (is (= 99 (emu/cpu-peek e spare)))
        (go! p -1)
        (is (= 0 (emu/cpu-peek e spare)))))))

(deftest some-things-go-on
  (let [{:keys [e] :as p} (playing (sample/rom "star-run"))
        run (atom [])
        go-on! (fn [n frames]
                 (reset! run [])
                 (rewind/move! e n (fn [_]) {:kept (fn [] [[0x07F0 (count @run)]])
                                             :before-frame! (fn [hidden done] (swap! run conj [done (frame-of hidden)]))
                                             :frames frames}))]
    (play! p 40)
    (let [end (frame-of e)]
      (testing "a frame that leads to the picture for each of theirs, and one more to draw it"
        (is (go-on! -5 1))
        (is (= [[0 (- end 7)] [1 (- end 6)]] @run))
        (is (= 2 (emu/cpu-peek e 0x07F0)) "what's kept is what it is afterwards")
        (is (go-on! -5 2))
        (is (= [[0 (- end 13)] [1 (- end 12)] [2 (- end 11)]] @run)))
      (testing "staying at the same moment"
        (is (go-on! 0 1))
        (is (= (- end 10) (frame-of e)))
        (is (= 2 (count @run)))
        (is (not (go-on! 0 0)) "is only a move if they're going on")))))

(deftest not-on-jsnes
  (let [e (jsnes/create {:on-frame (fn [_])})]
    (emu/load-rom! e (sample/rom "hello"))
    (dotimes [_ 3] (emu/frame! e) (rewind/remember! e))
    (is (not (rewind/available? e)))
    (is (nil? (rewind/move! e -1 (fn [_]) nil)))))
