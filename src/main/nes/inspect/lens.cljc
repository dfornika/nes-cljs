(ns nes.inspect.lens
  "Lenses: describing where a game keeps its variables, as data.

  To the machine, a game's state is just bytes. A lens names them. It's a
  map of field names to field specs, each spec saying where the value is
  and how to read it:

    {:score  [:digits 0x07DD 6]        ; six bytes, one decimal digit each
     :lives  [:u8 0x075A]
     :cursor [:struct 0x0050 [:x :u8, :y :u8]]
     :cards  [:array 0x0300 20 :u8]
     :status [:bits 0x0010 {:paused 7, :two-player 0}]}

  `interpret` applies a lens to a snapshot (see nes.inspect.snapshot) and returns
  a map with the same keys and the decoded values.

  A lens can also be a vector of [name spec] pairs. Maps with more than 8
  keys don't keep their order, so use pairs to control the order fields
  are shown in (e.g. in the Lens tab).

  Field types:
    [:u8 addr]              unsigned byte, 0-255
    [:s8 addr]              signed byte, -128 to 127
    [:u16 addr]             16-bit number, low byte first (the 6502's order)
    [:u24 addr]             24-bit number, low byte first
    [:u16.8 addr]           24-bit fixed point: a fraction byte, then a
                            16-bit whole number (positions on wide levels)
    [:u8.8 addr]            16-bit fixed point: a fraction byte, then a whole
    [:s8.8 addr]            byte, read as one number (the 16 bits / 256).
                            Common for positions and speeds finer than a
                            pixel. :s8.8 can be negative
    [:bcd addr n]           n bytes of binary-coded decimal, two digits
                            per byte, most significant byte first
    [:bcd-le addr n]        the same, least significant byte first
    [:digits addr n]        n bytes holding one decimal digit each, most
                            significant first (very common on the NES)
    [:bool addr]            true if the byte isn't 0
    [:bits addr {k bit}]    named single bits of one byte
    [:enum addr {n name}]   a byte that stands for one of a few things,
                            e.g. {0 \"air\" 1 \"ground\"}; values not
                            listed come out as the number, or as `other`
                            if that's given: [:enum addr {n name} other]
    [:flags addr {bit name} none]  the names of the bits that are set, in
                            words: \"dead, poison\"; `none` if there aren't any
    [:array addr n type]    n values of a fixed-size type, one after another
    [:struct addr [k type ...]]  fields of fixed-size types, one after another
    [:text addr n table]    n bytes of text, through a text table (a map
                            of byte -> string, see nes.inspect.text-table)
    [:screen-text table]    the text on screen right now, through a text
                            table: a vector of the lines that have any
    [:digits-le addr n]     as :digits, least significant first

  For values that aren't in whole bytes, or not in one place:
    [:bit addr n]           bit n of a byte (0-7), as true or false
    [:part addr from n]     some of a byte's bits, as a number: n of them,
                            starting at bit `from`. The high half of a byte
                            is [:part addr 4 4]
    [:split lo hi ...]      a number whose bytes are in different places,
                            lowest first. (A game with several enemies often
                            has a table of low bytes and one of high bytes)

  Made from other fields:
    [:adjust {:times a, :divide b, :plus c} spec]
                            a number, times a, divided by b, plus c (each
                            can be left out). For a world that's kept as
                            one less than it's shown: [:adjust {:plus 1} ...]
    [:sum [spec ...]]       numbers, added up
    [:group [[k spec] ...]] a map, like :struct, but of any fields
    [:enum spec {n name}]   :enum and :part can have a number field in
                            place of the address

  A table of things, one to a slot, as most games keep their enemies:
    [:table {:slots 6                        ; slots 0-5, or [1 6] for 1-6
             :in-use [:u8 0x000F]            ; leave out the slots where this is 0
             :columns [[:slot [:slot]]
                       [:type [:enum 0x0016 {6 \"Goomba\"}]]
                       [:x [:split 0x0087 0x006E]]]}]
  gives a vector of maps, one for each slot in use. Addresses are slot 0's
  (even if the slots start later), and the next slot's are one more. More keys:
    :every 16               the next slot's are 16 more
    :empty #{0xFF}          the values of :in-use that mean it's empty, if
                            not 0. (:in-use can be true or false too)
    :always #{0}            slots to show whatever :in-use says
  and in a table's fields:
    [:slot]                 which slot it is
    [:slot-bit addr]        true or false, from bytes with one bit for each
                            slot: slot 0 is bit 0 of addr, slot 8 bit 0 of
                            the next byte
    [:every n spec]         a field whose next slot is n bytes on, whatever
                            the table's :every
  [:count table] is how many slots are in use.

  And for lenses made at the REPL or in code, but not in a file:
    [:fn f]                 anything else: (f snapshot)

  The lenses for particular games are data files, resources/nes/lenses/*.edn:
  see nes.inspect.lens-file, and nes.inspect.lens-schema for exactly what's
  allowed.

  ROM: wrap a spec in [:rom ...] to read it from the cartridge instead of
  from RAM, with the address being an offset in the .nes file (counting
  its 16-byte header, as hex editors and ROM maps like Data Crystal's
  do):

    [:rom [:u8 0x038315]]            ; Mega Man 2's maximum energy
    [:rom [:array 0x02E952 14 :u8]]  ; a damage table

  Changing values: `writes` works out which bytes to write to give a field
  a new value (the Lens tab's editing uses it). A ROM field's new value is
  written into the cartridge of the running game: a live ROM hack."
  (:require [nes.util :as util]
            [clojure.string :as str]
            [nes.inspect.snapshot :as snapshot]
            [nes.inspect.text-table :as text-table]))

(def ^:private sizes {:u8 1 :s8 1 :u16 2 :u24 3 :u8.8 2 :s8.8 2 :u16.8 3 :bool 1 :enum 1 :bits 1})

(defn- size-of [type]
  (or (sizes type)
      (throw (ex-info (str "Can't use " type " inside :array or :struct; only fixed-size types: "
                           (keys sizes))
                      {:type type}))))

(defn- elem-type
  "An :array or :struct element type: a keyword (:u8) or a vector with
  extra arguments ([:enum {0 \"off\"}])."
  [t]
  (if (vector? t) (first t) t))

(defn- elem-spec [t addr]
  (if (vector? t) (into [(first t) addr] (rest t)) [t addr]))

(defn- struct-offsets
  "[[k type offset] ...] for a :struct's fields."
  [fields]
  (loop [[k t & more] fields, at 0, out []]
    (if k
      (recur more (+ at (size-of (elem-type t))) (conj out [k t at]))
      out)))

(defn- in-order
  "A map of [k v] pairs that keeps them in order, however many there are."
  [pairs]
  (apply array-map (mapcat identity pairs)))

(defn- read-with
  "Decode `spec` from snapshot `s`, getting bytes with (byte addr). In a
  :table, `slot` is which one, and `at-slot` gets bytes for tables of their
  own: (at-slot n) is a `byte` for one where each slot has n bytes."
  [s byte {:keys [slot at-slot] :as in-table} [type addr & args :as spec]]
  (let [bytes (fn [a n] (mapv #(byte (+ a %)) (range n)))
        part (fn [spec] (read-with s byte in-table spec))
        ;; for the types that take a field or an address
        value (fn [x] (if (vector? x) (part x) (byte x)))]
    (case type
      :u8 (byte addr)
      :s8 (when-let [b (byte addr)] (if (>= b 0x80) (- b 0x100) b))
      :u16 (let [lo (byte addr) hi (byte (inc addr))]
             (when (and lo hi) (bit-or lo (bit-shift-left hi 8))))
      :u24 (let [[lo mid hi] (bytes addr 3)]
             (when (and lo mid hi) (+ lo (* 256 mid) (* 65536 hi))))
      :u16.8 (let [f (byte addr) lo (byte (inc addr)) hi (byte (+ addr 2))]
               (when (and f lo hi)
                 (/ (+ f (* 256 lo) (* 65536 hi)) 256.0)))
      (:u8.8 :s8.8) (let [lo (byte addr) hi (byte (inc addr))]
                      (when (and lo hi)
                        (let [v (bit-or lo (bit-shift-left hi 8))]
                          ;; 256.0, not 256: on the JVM, dividing whole numbers gives a fraction (401/4)
                          (/ (if (and (= type :s8.8) (>= v 0x8000)) (- v 0x10000) v) 256.0))))
      :bool (some-> (byte addr) pos?)
      :bcd (let [[n] args]
             (reduce (fn [acc b] (+ (* acc 100)
                                    (* 10 (bit-shift-right b 4))
                                    (bit-and b 0xF)))
                     0 (bytes addr n)))
      :bcd-le (let [[n] args
                    digits (fn [b] (+ (* 10 (bit-shift-right b 4)) (bit-and b 0xF)))]
                (reduce (fn [acc b] (+ (* acc 100) (digits b))) 0 (rseq (bytes addr n))))
      :digits (let [[n] args]
                (reduce (fn [acc d] (+ (* acc 10) d)) 0 (bytes addr n)))
      :digits-le (let [[n] args]
                   (reduce (fn [acc d] (+ (* acc 10) d)) 0 (rseq (bytes addr n))))
      :enum (let [[names other] args
                  b (value addr)]
              (get names b (or other b)))
      :flags (let [[names none] args
                   b (byte addr)
                   on (when b (for [[bit nm] (sort-by key names) :when (bit-test b bit)] nm))]
               (if (seq on) (str/join ", " on) none))
      :bit (some-> (byte addr) (bit-test (first args)))
      :part (let [[from n] args]
              (some-> (value addr) (bit-shift-right from) (bit-and (dec (bit-shift-left 1 n)))))
      :split (let [bs (map byte (rest spec))]
               (when (every? some? bs)
                 (reduce (fn [acc b] (+ (* 256 acc) b)) 0 (reverse bs))))
      :adjust (let [{:keys [times divide plus]} addr]
                (when-let [v (part (first args))]
                  (cond-> v
                    times (* times)
                    ;; (a decimal: on the JVM, whole numbers would give a fraction)
                    divide (/ (double divide))
                    plus (+ plus))))
      :sum (let [vs (map part addr)]
             (when (every? some? vs) (reduce + vs)))
      :group (in-order (for [[k field] addr] [k (part field)]))
      :table (let [{:keys [slots every in-use empty always columns]} addr
                   [from to] (if (vector? slots) slots [0 (dec slots)])
                   empty (or empty #{0})]
               (vec (for [i (range from (inc to))
                          :let [at-slot (fn [n] #(byte (+ % (* i n))))
                                field (fn [spec]
                                        (read-with s (at-slot (or every 1)) {:slot i :at-slot at-slot} spec))]
                          :when (or (nil? in-use)
                                    (contains? always i)
                                    (let [v (field in-use)]
                                      (if (boolean? v) v (not (or (nil? v) (contains? empty v))))))]
                      (in-order (for [[k spec] columns] [k (field spec)])))))
      :count (count (part addr))
      :slot slot
      :slot-bit (when slot
                  ;; (one byte for every eight slots, so not where :every says)
                  (some-> ((at-slot 0) (+ addr (quot slot 8))) (bit-test (mod slot 8))))
      :every (when slot (read-with s (at-slot addr) in-table (first args)))
      :bits (let [[names] args
                  b (byte addr)]
              (into {} (for [[k bit] names] [k (bit-test b bit)])))
      :array (let [[n elem] args
                   size (size-of (elem-type elem))]
               (mapv #(read-with s byte in-table (elem-spec elem (+ addr (* % size)))) (range n)))
      :struct (let [[fields] args]
                (into {} (for [[k t at] (struct-offsets fields)]
                           [k (read-with s byte in-table (elem-spec t (+ addr at)))])))
      :text (let [[n table] args]
              (text-table/decode table (bytes addr n)))
      :screen-text (let [table addr   ; [:screen-text table]
                         nt (get-in s [:ppu :nametables])]
                     (vec (remove str/blank?
                                  (map str/trimr
                                       (text-table/screen-lines table #(nth nt (- % 0x2000)) 0x2000)))))
      :rom (read-with s #(snapshot/rom-byte s %) nil addr)   ; [:rom inner-spec]
      :fn ((second spec) s)
      (throw (ex-info (str "Unknown field type " type) {:spec spec})))))

(defn read-field
  "Decode one field spec (see the namespace docs) from snapshot `s`."
  [s spec]
  (read-with s #(snapshot/cpu-byte s %) nil spec))

(defn interpret
  "Apply `lens` (a map of field name -> field spec) to snapshot `s`."
  [lens s]
  (into {} (for [[k spec] lens] [k (read-field s spec)])))

;; ---------------------------------------------------------------------------
;; Changing values

(defn- digits-of
  "`v` as `n` decimal digits, most significant first."
  [v n]
  (mapv #(mod (quot v (reduce * (repeat % 10))) 10) (range (dec n) -1 -1)))

(defn- writes-with
  [s byte space [type addr & args] path value]
  (let [w (fn [a v] {:space space :addr a :value (bit-and v 0xFF)})
        number (fn [v] (if (number? v) v (util/parse-int v)))
        within (fn [spec path value] (writes-with s byte space spec path value))
        ;; put `v` in `n` of the byte's bits, from bit `from`, and keep the rest
        set-bits (fn [from n v]
                   (when-let [b (byte addr)]
                     (let [mask (bit-shift-left (dec (bit-shift-left 1 n)) from)]
                       [(w addr (bit-or (bit-and b (bit-not mask)) (bit-and (bit-shift-left v from) mask)))])))]
    (case type
      (:u8 :s8) [(w addr (number value))]
      :u16 (let [v (number value)] [(w addr v) (w (inc addr) (bit-shift-right v 8))])
      :u24 (let [v (number value)] [(w addr v) (w (inc addr) (bit-shift-right v 8)) (w (+ addr 2) (bit-shift-right v 16))])
      :u16.8 (let [v (util/round (* 256 (if (number? value) value (util/parse-number value))))]
               [(w addr v) (w (inc addr) (bit-shift-right v 8)) (w (+ addr 2) (bit-shift-right v 16))])
      (:u8.8 :s8.8) (let [v (util/round (* 256 (if (number? value) value (util/parse-number value))))]
                      [(w addr v) (w (inc addr) (bit-shift-right v 8))])
      :bool [(w addr (if value 1 0))]
      :enum (let [[names] args
                  by-name (into {} (map (fn [[n nm]] [nm n]) (sort-by key > names)))   ; the lowest, if two share a name
                  n (if (contains? by-name value) (by-name value) (number value))]
              (cond (nil? n) nil
                    (vector? addr) (within addr [] n)
                    :else [(w addr n)]))
      :bit (set-bits (first args) 1 (if value 1 0))
      ;; (part of another field can only be read)
      :part (when-let [v (and (number? addr) (number value))]
              (set-bits (first args) (second args) v))
      :split (when-let [v (number value)]
               (vec (map-indexed (fn [i a] (w a (bit-shift-right v (* 8 i)))) (cons addr args))))
      :adjust (let [{:keys [times divide plus]} addr]
                (when-let [v (if (number? value) value (util/parse-number value))]
                  (within (first args) []
                          (util/round (/ (* (- v (or plus 0)) (or divide 1)) (double (or times 1)))))))
      :group (let [[k & more] path]
               (some (fn [[fk spec]] (when (= fk k) (within spec more value))) addr))
      :bits (let [[names] args
                  [k] path
                  bit (names k)
                  b (byte addr)]
              (when (and bit b)
                [(w addr (if value (bit-or b (bit-shift-left 1 bit)) (bit-and b (bit-not (bit-shift-left 1 bit)))))]))
      :bcd (let [[n] args
                 ds (digits-of (number value) (* 2 n))]
             (vec (for [i (range n)]
                    (w (+ addr i) (+ (* 16 (nth ds (* 2 i))) (nth ds (inc (* 2 i))))))))
      :bcd-le (let [[n] args
                    ds (digits-of (number value) (* 2 n))]
                (vec (for [i (range n) :let [at (* 2 (- n 1 i))]]
                       (w (+ addr i) (+ (* 16 (nth ds at)) (nth ds (inc at)))))))
      :digits (let [[n] args]
                (vec (map-indexed #(w (+ addr %1) %2) (digits-of (number value) n))))
      :digits-le (let [[n] args]
                   (vec (map-indexed #(w (+ addr %1) %2) (reverse (digits-of (number value) n)))))
      :array (let [[n elem] args
                   [i & more] path]
               (when (and (int? i) (< -1 i n))
                 (writes-with s byte space (elem-spec elem (+ addr (* i (size-of (elem-type elem))))) more value)))
      :struct (let [[fields] args
                    [k & more] path]
                (some (fn [[fk t at]] (when (= fk k) (writes-with s byte space (elem-spec t (+ addr at)) more value)))
                      (struct-offsets fields)))
      :text (let [[n table] args]
              (when-let [bs (text-table/encode table value)]
                ;; pad (with whatever the table uses for a space) or cut to n
                (let [pad (or (first (text-table/encode table " ")) (last bs) 0)]
                  (vec (map-indexed #(w (+ addr %1) %2)
                                    (take n (concat bs (repeat pad))))))))
      :rom (writes-with s #(snapshot/rom-byte s %) :rom addr path value)
      nil)))

(defn writes
  "The bytes to write to give field `spec` the value `value`, as a vector
  of {:space :cpu/:rom :addr :value}, or nil if that field can't be
  changed (tables, sums, computed fields, the screen). For part of an :array, :struct
  or :bits field, `path` says which part: [3], [:x], [:paused]. `s` is a
  snapshot, for fields that change some bits of a byte and keep the rest."
  ([s spec value] (writes s spec [] value))
  ([s spec path value]
   (writes-with s #(snapshot/cpu-byte s %) :cpu spec path value)))

(defn editable?
  "Can field `spec` (or its part at `path`) be changed?"
  ([spec] (editable? spec []))
  ([[type addr & args] path]
   (case type
     (:u8 :s8 :u16 :u24 :u8.8 :s8.8 :u16.8 :bool :bcd :bcd-le :digits :digits-le :text :bit :split)
     (empty? path)
     :enum (and (empty? path) (or (not (vector? addr)) (editable? addr)))
     :part (and (empty? path) (number? addr))
     :adjust (and (empty? path) (editable? (first args)))
     :group (and (seq path)
                 (some (fn [[k spec]] (when (= k (first path)) (editable? spec (rest path)))) addr))
     :bits (= 1 (count path))
     :array (and (seq path) (editable? (elem-spec (second args) 0) (rest path)))
     :struct (and (seq path)
                  (some (fn [[k t]] (when (= k (first path)) (editable? (elem-spec t 0) (rest path))))
                        (partition 2 (first args))))
     :rom (editable? addr path)
     false)))

;; ---------------------------------------------------------------------------
;; Which lenses go with which game
;;
;; A game can have any number of lenses, each looking at a different part
;; of its state (the board, the player, the sound engine...). Each one is
;; registered as a map:
;;
;;   {:rom    "a1b2c3..."     ; which game: the ROM's SHA-1 (see nes.rom/rom-hash),
;;                            ; or its file name, or :any for every game
;;    :name   "Board"         ; unique for that game
;;    :doc    "What it shows" ; optional
;;    :fields {...}           ; the lens itself: field name -> spec
;;    :objects {...}}         ; optional: where the game keeps the things that
;;                            ; move about (see nes.inspect.objects)
;;
;; The SHA-1 is of the ROM without its 16-byte header, the same as ROM
;; databases like No-Intro list, so it doesn't matter what the file is
;; called. A file name is handy while exploring, before you've looked up
;; the hash.
;;
;; One from a file that the user opened also has :file, the file's name. It's
;; used instead of any other lens of the same name, for as long as the file's
;; open: the other is still here, for when it's closed (`forget-file!`).

;; {[rom name file] entry}
(defonce registry (atom {}))

;; Registration order, so lenses are listed in the order they were added
(defonce ^:private counter (atom 0))

(defn register!
  "Add a lens (a map, see above), replacing any lens with the same :rom
  and :name (and :file, if it's from one). Returns its key.

  The older two-argument form, (register! rom-name fields), registers
  `fields` under the name \"Main\"."
  ([{:keys [rom name fields file] :as entry}]
   (assert (and rom name fields) "A lens needs :rom, :name and :fields")
   (let [k [rom name file]]
     (swap! registry update k
            (fn [old] (assoc entry :order (or (:order old) (swap! counter inc)))))
     k))
  ([rom fields]
   (register! {:rom rom :name "Main" :fields fields})))

(defn unregister!
  "Remove the lens registered as [rom name]."
  [rom name]
  (swap! registry dissoc [rom name nil])
  nil)

;; {sha1 {file title}}, the file being nil for the ones we came with
(defonce ^:private games (atom {}))

(defn- title-of [sha1]
  (let [titles (get @games sha1)]
    (or (get titles nil) (first (vals titles)))))

(defn game!
  "Say that the ROM with this `sha1` is the game called `title`, for
  listing the games we have lenses for. `file` is the user's file that says
  so, if it's one of those."
  ([sha1 title] (game! sha1 title nil))
  ([sha1 title file]
   (swap! games assoc-in [sha1 file] title)))

(defn forget-file!
  "Remove everything that's from the user's file called `file`."
  [file]
  (swap! registry (fn [r] (into {} (remove #(= file (:file (val %)))) r)))
  (swap! games (fn [g] (into {} (for [[sha1 titles] g
                                      :let [others (dissoc titles file)]
                                      :when (seq others)]
                                  [sha1 others]))))
  nil)

(defn known-games
  "The games we have lenses for: [{:sha1 ... :title ...}], by title."
  []
  (vec (sort-by :title (for [sha1 (keys @games)] {:sha1 sha1 :title (title-of sha1)}))))

(defn matches?
  "Does lens `entry` apply to the ROM described by `rom`
  ({:sha1 ... :name ...}, as in the app db)? How it matched: :sha1,
  :file-name, :any, or nil. :borrowed if it's for the game the user says to
  treat this one as (`:treat-as` in `rom`, a SHA-1)."
  [entry rom]
  (let [k (:rom entry)]
    (cond
      (= k :any) :any
      (and (:sha1 rom) (= k (:sha1 rom))) :sha1
      (and (:name rom) (= k (:name rom))) :file-name
      (and (:treat-as rom) (= k (:treat-as rom))) :borrowed)))

(defn lenses-for
  "The lenses that apply to `rom` ({:sha1 ... :name ...}): those from files
  the user has opened, then the game's own, then ones for every game. Where
  some share a name, only one is there: the one from the file opened last,
  or if none's from a file, the first. Each has :matched-by added."
  [rom]
  (let [found (->> (vals @registry)
                   (keep #(when-let [how (matches? % rom)] (assoc % :matched-by how)))
                   (sort-by (juxt #(nil? (:file %)) #(= :any (:matched-by %)) :order)))
        chosen (update-vals (group-by :name found)
                            #(or (last (filter :file %)) (first %)))]
    (filterv #(identical? % (chosen (:name %))) found)))

(defn lens-for
  "The first lens (its fields) registered for `rom`, a map
  {:sha1 ... :name ...} or just a file name. nil if the game has none of
  its own."
  [rom]
  (let [rom (if (string? rom) {:name rom} rom)]
    (->> (lenses-for rom)
         (remove #(= :any (:matched-by %)))
         first
         :fields)))

(defn default-lens
  "With no game-specific lens, the most interpretable thing we can say
  without knowing the game: the CPU's registers and where the stack is."
  [s]
  {:cpu (:cpu s)
   :stack (let [sp (get-in s [:cpu :sp])]
            (snapshot/cpu-bytes s (+ 0x101 sp) (- 0xFF sp)))
   :visible-sprites (count (remove #(>= % 0xEF) (take-nth 4 (get-in s [:ppu :oam]))))})

(register! {:rom :any
            :name "Machine"
            :doc "What any game's state shows without knowing the game: the CPU, the stack, how many sprites are on screen."
            :fields [[:cpu [:fn :cpu]]
                     [:stack [:fn #(:stack (default-lens %))]]
                     [:visible-sprites [:fn #(:visible-sprites (default-lens %))]]]})

;; ---------------------------------------------------------------------------
;; A lens as text

(defn addresses
  "The addresses in field `spec`, in the order they're written: for a
  :table, slot 0's."
  [[type & [x & more :as args]]]
  (case type
    (:fn :slot :screen-text) []
    (:enum :part) (if (vector? x) (addresses x) [x])
    :split (vec args)
    (:adjust :every) (addresses (first more))
    :sum (into [] (mapcat addresses) x)
    :group (into [] (mapcat (comp addresses second)) x)
    (:rom :count) (addresses x)
    :table (into [] (mapcat addresses) (concat (when-let [in-use (:in-use x)] [in-use]) (map second (:columns x))))
    [x]))

(defn- data-source
  "`x` as EDN, tables of numbers in order."
  [x]
  (pr-str (if (and (map? x) (every? int? (keys x))) (into (sorted-map) x) x)))

(defn- spec-source
  "A field spec as EDN, with its addresses in hex."
  [[type & [x & more :as args]]]
  (let [address #(if (vector? %) (spec-source %) (str "0x" (util/hex-digits % 4)))
        pairs (fn [kvs] (str "[" (str/join " " (for [[k spec] kvs] (str "[" (pr-str k) " " (spec-source spec) "]"))) "]"))
        written (case type
                  (:slot :screen-text) (map data-source args)
                  :split (map address args)
                  (:adjust :every) [(pr-str x) (spec-source (first more))]
                  :sum [(str "[" (str/join " " (map spec-source x)) "]")]
                  :group [(pairs x)]
                  (:rom :count) [(spec-source x)]
                  :table [(str "{"
                               (str/join ", " (for [k [:slots :every :in-use :empty :always :columns] :when (contains? x k)]
                                                (str (pr-str k) " "
                                                     (case k
                                                       :in-use (spec-source (x k))
                                                       :columns (pairs (x k))
                                                       (pr-str (x k))))))
                               "}")]
                  (cons (address x) (map data-source more)))]
    (str "[" (str/join " " (cons (pr-str type) written)) "]")))

(defn source
  "Lens `entry` as the text of a lens file (see nes.inspect.lens-file). It's
  for the ROM with this `sha1`, if that's given, otherwise for the one it's
  registered for. Fields computed by a function can't go in a file, so
  there's a comment in place of each. `title` is what to call the game, if
  it's not one we know."
  ([entry] (source entry nil nil))
  ([entry sha1] (source entry sha1 nil))
  ([{:keys [rom name doc fields objects]} sha1 title]
   (let [rom (or sha1 rom)]
     (str "{:roms {" (pr-str rom) " " (pr-str (or (title-of rom) title "")) "}\n"
          " :lenses\n"
          " [{:name " (pr-str name)
          (when doc (str "\n   :doc " (pr-str doc)))
          "\n   :fields\n   ["
          (str/join "\n    " (for [[k [type :as spec]] fields]
                               (if (= type :fn)
                                 (str "; " (pr-str k) " is computed by a function")
                                 (str "[" (pr-str k) " " (spec-source spec) "]"))))
          "\n    ]"
          (when objects (str "\n   :objects " (pr-str objects)))
          "}]}\n"))))
