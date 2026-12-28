(ns nes.save-state
  "Saving, restoring and forking a whole console (nes.machine).

    (def then (save m))       ; this moment, as a value
    ;; ...play on...
    (restore! m then)         ; and back to it
    (def other (fork m))      ; a second console, carrying on from here

  A console is predictable: from the same state, with the same buttons
  pressed on the same frames, it does exactly the same thing again. So a
  saved state is a point the game can carry on from in as many ways as you
  like.

  ## What's in a state

  What a game can change, and nothing else: about 13 KB for most
  cartridges, or 21 KB if the tiles are in RAM.

    :memory   the console's RAM, nametables, sprites and palettes, and the
              cartridge's RAM, by name
    :chips    the numbers inside the CPU, the PPU and the sound chip
    :console  nes.machine's own (which buttons are held, DMA under way...)
    :mapper   the cartridge's mapper chip
    :picture  the picture (120 KB), if asked for
    :cart     which kind of cartridge it came from

  Not the ROM, which a game can't change. So a state can go into a console
  whose ROM has been edited since: the new game, at the old moment. It has
  to be the same shape of cartridge, or `restore!` throws.

  Nor how the console is being watched: breakpoints, the traffic count,
  the code/data log and muted channels stay as they are when you restore.

  ## Keeping a lot of them

  Between one frame and the next, a game changes only a little of its
  memory. So each memory is kept as pages of 256 bytes, and

    (save m {:since earlier})

  uses the pages of `earlier` again wherever they're still the same,
  rather than copying them. (Clojure's own collections share their
  unchanged parts in the same way.) That's safe because a state never
  changes once it's made. Each state is still whole: drop `earlier`, and
  the pages this one uses stay.

  ## The picture

  The PPU draws a new picture every frame, so between pictures the last
  one makes no difference to what happens next. It's there to look at: so
  that a paused console can show the moment it went back to. `save` keeps
  it unless told `:picture? false`, as something keeping one state per
  frame would. (A state saved partway through a picture always has it, as
  the finished lines won't be drawn again.)"
  (:require [nes.apu.core :as apu]
            [nes.bytes :as bytes]
            [nes.cartridge :as cart]
            [nes.code-recorder :as recorder]
            [nes.machine :as machine]
            [nes.ppu.core :as ppu]))

;; ---------------------------------------------------------------------------
;; The parts

(def ^:private console-keys
  "The fields of a machine's `:s` that are part of its state."
  #js ["bus" "cycles" "stolen" "irqs"
       "dmaPage" "dmaLeft" "dmaByte" "dmaFull" "dmaHalt" "dmcWait"
       "frames" "frameDone"
       "nmiLevel" "raised" "raisedAt" "dotsLeft" "nmiPending" "nmiNow"
       "dataBus" "strobe" "held1" "held2" "shift1" "shift2"
       "scrollX" "scrollY" "owed" "quiet" "instrPc" "skipExec"])

(def ^:private watching-keys
  "The rest of them: who's watching and listening, which isn't. (And
  irqCart, which follows from the cartridge.)"
  #js ["sink" "irqCart" "watched" "traffic" "recorder" "bpFlags" "bps" "hit"])

(defn unknown-keys
  "Fields of `:s` that are in neither list: there shouldn't be any. (For a
  test, so that a new one can't be forgotten here.)"
  [{:keys [s]}]
  (remove (set (concat console-keys watching-keys)) (js/Object.keys s)))

(defn- memories
  "The byte arrays a game can change, by name."
  [{:keys [ram ppu cart]}]
  (assoc (cart/writable cart)
         :ram ram
         :oam (:oam ppu)
         :palette (:palette ppu)
         :secondary (:secondary ppu)
         :units (:units ppu)))

(defn- chips
  "The arrays of numbers inside the chips, by name."
  [{:keys [cpu ppu apu]}]
  {:cpu cpu :ppu-regs (:regs ppu) :ppu-core (:core ppu)
   :apu (:state apu) :signal (:signal apu)})

(defn- cart-shape
  "What has to be the same about two cartridges for one's state to fit the
  other."
  [cart]
  {:mapper (set (keys (cart/mapper-state cart)))      ; each kind has its own
   :prg-size (bytes/size (cart/prg cart))
   :memories (into {} (map (fn [[k a]] [k (bytes/size a)])) (cart/writable cart))})

;; ---------------------------------------------------------------------------
;; Pages

(def ^:const page-size 256)

(defn- page-same?
  "Is `page` what's in `array` from `from`?"
  [^js page ^js array from]
  (let [n (.-length page)]
    (loop [i 0]
      (cond
        (== i n) true
        (== (aget page i) (aget array (+ from i))) (recur (inc i))
        :else false))))

(defn- pages
  "The contents of `array`, as a JS array of pages. Uses those of `before`
  (the pages of the same memory in an earlier state, or nil) that haven't
  changed, or `before` itself if none have."
  [^js array ^js before]
  (let [size (.-length array)
        before (when (and before (== (.-length before) (js/Math.ceil (/ size page-size)))) before)]
    (loop [from 0, out #js [], new? (nil? before)]
      (if (>= from size)
        (if new? out before)
        (let [old (when before (aget before (.-length out)))
              keep? (and (some? old) (page-same? old array from))]
          (.push out (if keep? old (.slice array from (min size (+ from page-size)))))
          (recur (+ from page-size) out (or new? (not keep?))))))))

(defn- put-pages! [^js array ^js pages]
  (dotimes [i (.-length pages)]
    (.set array (aget pages i) (* i page-size))))

;; ---------------------------------------------------------------------------
;; Saving and restoring

(defn save
  "The state of console `m` right now, as a value that never changes.
  Options:

    :since     an earlier state of the same game: memory that hasn't
               changed since then is shared with it, not copied
    :picture?  keep the picture too (default true; see above)"
  ([m] (save m nil))
  ([{:keys [cart ppu ^js s] :as m} {:keys [since picture?] :or {picture? true}}]
   (let [before (:memory since)]
     {:cart (or (:cart since) (cart-shape cart))
      :memory (reduce-kv (fn [out k a] (assoc out k (pages a (get before k)))) {} (memories m))
      :chips (reduce-kv (fn [out k a] (assoc out k (bytes/copy a))) {} (chips m))
      :mapper (cart/mapper-state cart)
      :console (.map console-keys (fn [k] (aget s k)))
      :picture (when (or picture? (< (ppu/line ppu) 240))
                 ;; the numbers are under 512: 2 bytes each will do
                 {:pixels (js/Uint16Array.from (:picture ppu))
                  :drawn (bytes/copy (:drawn ppu))})})))

(defn restore!
  "Put `state` (from `save`) into console `m`, which carries on from there.
  Throws, leaving `m` as it was, if the state is from another shape of
  cartridge. Returns `m`."
  [{:keys [cart ppu apu ^js s] :as m} {:keys [memory console mapper picture] :as state}]
  (when-not (= (:cart state) (cart-shape cart))
    (throw (ex-info "This state is from a different kind of cartridge"
                    {:state (:cart state) :console (cart-shape cart)})))
  (let [saved (:chips state)]
    (doseq [[k a] (memories m)] (put-pages! a (get memory k)))
    (doseq [[k a] (dissoc (chips m) :apu :signal)] (bytes/copy-into! a (get saved k) 0))
    (apu/restore! apu (:apu saved) (:signal saved)))
  (cart/set-mapper-state! cart mapper)
  (.forEach console-keys (fn [k i] (aset s k (aget console i))))
  (when-let [{:keys [pixels drawn]} picture]
    (bytes/copy-into! (:picture ppu) pixels 0)
    (bytes/copy-into! (:drawn ppu) drawn 0))
  ;; what was going on isn't any more
  (set! (.-hit s) nil)
  (when-some [r (.-recorder s)] (recorder/start-over! r))
  m)

(defn fork
  "Another console, carrying on from exactly where `m` is, with a copy of
  its cartridge. They share nothing, so whatever happens to one doesn't
  happen to the other. Nobody is watching or listening to the new one: it
  has no breakpoints and no sound sink.

  To try many things from one moment, one fork is enough: `restore!` it
  to the same state before each."
  [{:keys [cart apu] :as m}]
  (restore! (machine/assemble (cart/twin cart) (apu/sample-rate apu)) (save m)))

;; ---------------------------------------------------------------------------
;; Looking at states

(defn- console-value [state k]
  (aget (:console state) (.indexOf console-keys k)))

(defn frame "Which frame `state` was saved in." [state] (console-value state "frames"))
(defn cycles "How many CPU cycles had gone by at `state`." [state] (console-value state "cycles"))

(defn replay!
  "Run console `m` (one kept for this: see `fork`) through the frames that
  led from the first of `states` to the last, to draw its picture again.
  They're from one frame after another; the buttons in each frame are the
  ones held in the state after it, as they change between frames.
  `before-frame!` is called before each, with how many have been run."
  [{:keys [^js s] :as m} [from & more] before-frame!]
  (restore! m from)
  (doseq [[i after] (map-indexed vector more)]
    (before-frame! i)
    (set! (.-held1 s) (console-value after "held1"))
    (set! (.-held2 s) (console-value after "held2"))
    (machine/frame! m))
  m)

(defn- same-array? [^js a ^js b]
  (or (identical? a b)
      (and (== (.-length a) (.-length b))
           (loop [i 0]
             (cond (== i (.-length a)) true
                   (= (aget a i) (aget b i)) (recur (inc i))
                   :else false)))))

(defn- same-pages? [^js a ^js b]
  (or (identical? a b)
      (and (== (.-length a) (.-length b))
           (every? #(same-array? (aget a %) (aget b %)) (range (.-length a))))))

(defn differences
  "What's different between two states, as a set of paths ([:memory :ram],
  [:console \"cycles\"]...): empty if a console would carry on the same way
  from both. (Pictures aren't compared.)"
  [a b]
  (into #{}
        (concat
         (for [k [:cart :mapper] :when (not= (k a) (k b))] [k])
         (for [k (keys (:memory a)) :when (not (same-pages? (get-in a [:memory k]) (get-in b [:memory k])))] [:memory k])
         (for [k (keys (:chips a)) :when (not (same-array? (get-in a [:chips k]) (get-in b [:chips k])))] [:chips k])
         (for [[i k] (map-indexed vector console-keys)
               :when (not= (aget (:console a) i) (aget (:console b) i))] [:console k]))))

(defn size
  "Bytes of data held by `states` together, counting what they share once.
  (Not the overhead of the arrays that hold it, which depends on the
  browser.)"
  [states]
  (let [seen (js/Set.)
        measure (fn [total ^js a] (if (.has seen a) total (do (.add seen a) (+ total (.-byteLength a)))))]
    (reduce (fn [total {:keys [memory chips console picture]}]
              (as-> total n
                (reduce (fn [n ps] (reduce measure n ps)) n (vals memory))
                (reduce measure n (vals chips))
                (reduce measure n (vals picture))
                (+ n (* 8 (.-length console)))))
            0 states)))
