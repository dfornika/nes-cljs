(ns nes.code-log-files
  "Saving a code/data log (nes.code-log) as a file, three ways.

  FCEUX and Mesen each have a .cdl format, a byte of flags for every byte
  of the ROM, and each leaves out things the other keeps. Ours keeps
  everything, as a table to open in a spreadsheet or read with a few lines
  of code:

    # NES code log, version 1
    # rom_sha1: 3fce355b293344c78729b9627d820ddaf4945614
    # mapper: 0
    # prg_size: 16384
    # frames: 312
    offset  size  cpu_address  seen  marks                        calls
    2185    2     $C889        code  instruction,subroutine,main  312
    2187    2     $C88B        code  instruction,main             0

  (with a tab between columns). A row is one instruction, or a stretch of
  data that was all read the same way. Bytes that were never seen have no
  row. The columns:

    offset       where it is in the program ROM, counting from 0. (The
                 .nes file has a 16-byte header before that.)
    size         how many bytes
    cpu_address  where the CPU saw it, the last time it was used
    seen         `code` if it ran, `data` if it was read, or `both`
    marks        any of these, with commas between:
                   instruction    an instruction starts here
                   subroutine     a JSR went here
                   jump_target    reached through a jump table
                   nmi            ran in the NMI handler
                   main           ran outside it
                   indirect_data  read through a pointer: LDA ($nn),Y
                   sample         read by the sound chip
    calls        how many times a JSR went here

  None of the three has any of the ROM's own bytes in it."
  (:require [clojure.string :as str]
            [nes.bytes :as bytes]
            [nes.code-log :as cl]
            [zeropage.disasm :as disasm]))

(defn- flag? [byte flag] (pos? (bit-and byte flag)))

;; ---------------------------------------------------------------------------
;; FCEUX

(defn fceux
  "The log as a .cdl file for FCEUX: the PRG ROM's flags, then one byte per
  CHR ROM byte (left 0: CHR isn't recorded)."
  [{:keys [flags]} chr-size]
  (bytes/copy-into! (bytes/make (+ (bytes/size flags) chr-size)) flags 0))

;; ---------------------------------------------------------------------------
;; Mesen 2

(defn crc32
  "The CRC-32 checksum of a byte array: the one zip files use."
  [array]
  #?(:clj (.getValue (doto (java.util.zip.CRC32.) (.update ^bytes array)))
     :cljs (let [n (bytes/size array)]
             (loop [i 0 crc -1]
               (if (== i n)
                 (unsigned-bit-shift-right (bit-not crc) 0)
                 (recur (inc i)
                        (loop [k 0 c (bit-xor crc (bytes/at array i))]
                          (if (== k 8)
                            c
                            (recur (inc k)
                                   (if (odd? c)
                                     (bit-xor (unsigned-bit-shift-right c 1) 0xEDB88320)
                                     (unsigned-bit-shift-right c 1)))))))))))

(def ^:private mesen-jump-target 0x04)
(def ^:private mesen-subroutine 0x08)
(def ^:private mesen-sample 0x80)

(defn- ran-at
  "The PRG offset of CPU address `target`, if an instruction there was seen
  to run. `near` is an offset known to be at CPU address `near-address`:
  the target is either in the same bank as that, or in the last one."
  [{:keys [flags extra]} near near-address target]
  (let [n (bytes/size flags)]
    (some (fn [i]
            (when (and (< -1 i n)
                       (flag? (bytes/at extra i) cl/extra-instruction)
                       (= target (cl/cpu-address (bytes/at flags i) i)))
              i))
          [(+ near (- target near-address))
           (- n (- 0x10000 target))])))

(defn- jump-targets
  "Where the branches and jumps that ran go, as PRG offsets. We don't record
  whether a branch was taken, so this is every one whose target ran."
  [{:keys [flags extra] :as log} prg]
  (for [i (range (bytes/size flags))
        :when (flag? (bytes/at extra i) cl/extra-instruction)
        :let [address (cl/cpu-address (bytes/at flags i) i)
              {:keys [mnemonic mode operand target]}
              (disasm/decode (fn [a]
                               (let [j (+ i (- a address))]
                                 (when (< -1 j (bytes/size prg)) (bytes/at prg j))))
                             address)
              goes-to (cond (= mode :rel) target
                            (and (= mnemonic :jmp) (= mode :abs)) operand)
              found (when goes-to (ran-at log i address goes-to))]
        :when found]
    found))

(defn- interrupt-handlers
  "Where the NMI and IRQ handlers start, if they ran, as PRG offsets."
  [log prg]
  (let [n (bytes/size prg)]
    (for [vector-at [(- n 6) (- n 2)]
          :let [target (bit-or (bytes/at prg vector-at)
                               (bit-shift-left (bytes/at prg (inc vector-at)) 8))
                found (ran-at log vector-at (+ 0x10000 (- vector-at n)) target)]
          :when found]
      found)))

(defn mesen
  "The log as a .cdl file for Mesen 2: 'CDLv2', the PRG ROM's checksum (so
  Mesen can tell which game it's for), then the PRG and CHR ROM's flags.
  `prg` is the PRG ROM. The layout is from Mesen's
  Core/Debugger/CodeDataLogger.cpp and DebugTypes.h."
  [{:keys [flags extra] :as log} prg chr-size]
  (let [n (bytes/size flags)
        header 9
        crc (crc32 prg)
        out (bytes/make (+ header n chr-size))
        mark! (fn [i flag] (bytes/put! out (+ header i) (bit-or flag (bytes/at out (+ header i)))))]
    (bytes/copy-into! out (bytes/from [0x43 0x44 0x4C 0x76 0x32]) 0) ; CDLv2
    (dotimes [i 4]
      (bytes/put! out (+ 5 i) (bit-and 0xFF (unsigned-bit-shift-right crc (* 8 i)))))
    (dotimes [i n]
      (let [f (bytes/at flags i)]
        (mark! i (bit-or (bit-and f (bit-or cl/flag-code cl/flag-data))
                         (if (flag? f cl/flag-sample) mesen-sample 0)
                         (if (flag? f cl/flag-indirect-code) mesen-jump-target 0)
                         (if (flag? (bytes/at extra i) cl/extra-subroutine) mesen-subroutine 0)))))
    (doseq [i (jump-targets log prg)] (mark! i mesen-jump-target))
    (doseq [i (interrupt-handlers log prg)] (mark! i mesen-subroutine))
    out))

;; ---------------------------------------------------------------------------
;; Ours

(def ^:private title "# NES code log, version 1")

(def ^:private columns ["offset" "size" "cpu_address" "seen" "marks" "calls"])

(def ^:private seen-names {cl/flag-code "code" cl/flag-data "data" 3 "both"})

(def ^:private marks
  "Each mark's name, and the bit for it: which array, and which flag."
  [["instruction" :extra cl/extra-instruction]
   ["subroutine" :extra cl/extra-subroutine]
   ["jump_target" :flags cl/flag-indirect-code]
   ["nmi" :extra cl/extra-nmi]
   ["main" :extra cl/extra-main]
   ["indirect_data" :flags cl/flag-indirect-data]
   ["sample" :flags cl/flag-sample]])

(defn- row-end
  "One past the last byte of the row starting at `i`. It goes on while the
  bytes were used the same way, nothing else starts, and we're in the same
  8 KB of ROM (the next 8 KB might be anywhere in CPU memory). Only a row's
  first byte can be a jump target."
  [{:keys [flags extra]} i]
  (let [n (bytes/size flags)
        same (bit-and (bytes/at flags i) (bit-not cl/flag-indirect-code))]
    (loop [j (inc i)]
      (if (and (< j n)
               (= same (bytes/at flags j))
               (zero? (bytes/at extra j))
               (pos? (bit-and j 0x1FFF)))
        (recur (inc j))
        j))))

(defn- row [{:keys [flags extra calls]} i end]
  (let [f (bytes/at flags i)
        e (bytes/at extra i)]
    (str/join "\t" [i
                    (- end i)
                    (disasm/hex (cl/cpu-address f i) 4)
                    (seen-names (bit-and f 3))
                    (str/join "," (for [[mark array bit] marks
                                        :when (flag? (if (= array :flags) f e) bit)]
                                    mark))
                    (bytes/word-at calls i)])))

(defn table
  "The log as text, in our own format (see the top of this file).
  `rom` is {:sha1 :mapper}."
  [{:keys [flags frames] :as log} {:keys [sha1 mapper]}]
  (let [n (bytes/size flags)
        rows (loop [i 0 out (transient [])]
               (cond (>= i n) (persistent! out)
                     (zero? (bit-and 3 (bytes/at flags i))) (recur (inc i) out)
                     :else (let [end (row-end log i)]
                             (recur (long end) (conj! out (row log i end))))))]
    (str (str/join "\n" (concat [title
                                 (str "# rom_sha1: " sha1)
                                 (str "# mapper: " mapper)
                                 (str "# prg_size: " n)
                                 (str "# frames: " frames)
                                 (str/join "\t" columns)]
                                rows))
         "\n")))

(defn table?
  "Is `text` a log in our own format?"
  [text]
  (str/starts-with? text "# NES code log"))

(defn- from-hex [text]
  #?(:clj (Long/parseLong text 16) :cljs (js/parseInt text 16)))

(defn read-table
  "Read our own format back. Returns the log, {:flags :extra :calls :frames},
  with the game's :rom-sha1 and :mapper. Throws if it can't."
  [text]
  (let [lines (str/split-lines text)
        [notes [header & rows]] (split-with #(str/starts-with? % "#") lines)
        note (into {} (keep #(let [[_ k v] (re-matches #"# (\w+): (.*)" %)] (when k [k v]))) notes)
        size (some-> (note "prg_size") parse-long)]
    (when-not (= title (first notes))
      (throw (ex-info "This isn't a version 1 NES code log." {:first-line (first lines)})))
    (when-not (and size (= columns (some-> header (str/split #"\t"))))
      (throw (ex-info "This code log's size or column names are missing." {:header header})))
    (let [flags (bytes/make size)
          extra (bytes/make size)
          calls (bytes/make-words size)
          seen-bits (into {} (map (fn [[bits text]] [text bits])) seen-names)]
      (doseq [line rows
              :when (seq line)
              :let [[offset length address seen names n] (str/split line #"\t")
                    start (parse-long offset)
                    end (+ start (parse-long length))
                    has? (set (str/split names #","))
                    bits (fn [array] (reduce bit-or 0 (for [[mark a bit] marks :when (and (= a array) (has? mark))] bit)))
                    window (bit-and 3 (bit-shift-right (from-hex (subs address 1)) 13))
                    f (bit-or (seen-bits seen) (bit-shift-left window 2) (bits :flags))]]
        (when (> end size)
          (throw (ex-info "This code log has a row past the end of the ROM." {:row line})))
        (doseq [i (range start end)]
          (bytes/put! flags i (if (= i start) f (bit-and f (bit-not cl/flag-indirect-code)))))
        (bytes/put! extra start (bits :extra))
        (bytes/put-word! calls start (parse-long n)))
      {:flags flags :extra extra :calls calls
       :frames (or (some-> (note "frames") parse-long) 0)
       :rom-sha1 (note "rom_sha1")
       :mapper (some-> (note "mapper") parse-long)})))
