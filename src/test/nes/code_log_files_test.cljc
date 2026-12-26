(ns nes.code-log-files-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [nes.bytes :as bytes]
            [nes.code-log :as cl]
            [nes.code-log-files :as files]))

;; A 32 KB game. At $C000: LDX #4 / loop: DEX / BNE loop / JMP $C010.
;; At $C010, a subroutine: LDA ($20),Y / RTS. The NMI handler is at $C020.
(def ^:private size 32768)

(def ^:private prg
  (let [a (bytes/make size)]
    (doseq [[at values] {0x4000 [0xA2 4 0xCA 0xD0 0xFD 0x4C 0x10 0xC0]
                         0x4010 [0xB1 0x20 0x60]
                         0x4020 [0x40]
                         0x7FFA [0x20 0xC0 0x00 0xC0 0x20 0xC0]}]
      (bytes/copy-into! a (bytes/from values) at))
    a))

(defn- example-log []
  (let [flags (bytes/make size)
        extra (bytes/make size)
        calls (bytes/make-words size)
        window2 (bit-shift-left 2 2)
        code! (fn [at length f e]
                (dotimes [i length] (bytes/put! flags (+ at i) (bit-or cl/flag-code window2 (if (zero? i) f 0))))
                (bytes/put! extra at (bit-or cl/extra-instruction e)))
        data! (fn [from to f]
                (doseq [i (range from to)]
                  (bytes/put! flags i (bit-or (bytes/at flags i) cl/flag-data f))))]
    (doseq [[at length] [[0x4000 2] [0x4002 1] [0x4003 2] [0x4005 3]]]
      (code! at length 0 cl/extra-main))
    (code! 0x4010 2 cl/flag-indirect-code (bit-or cl/extra-subroutine cl/extra-main cl/extra-nmi))
    (bytes/put-word! calls 0x4010 70000)
    (code! 0x4012 1 0 cl/extra-main)
    (code! 0x4020 1 0 cl/extra-nmi)
    (data! 0x4012 0x4013 0)                     ; an instruction also read as data
    (data! 0x1FF0 0x2010 cl/flag-indirect-data) ; across two 8 KB banks, both seen at $8000
    (data! 0x4100 0x4110 (bit-or window2 cl/flag-sample))
    {:flags flags :extra extra :calls calls :frames 3}))

(def ^:private rom {:sha1 "abc123" :mapper 0})

(deftest fceux
  (let [f (files/fceux (example-log) 8192)]
    (is (= (+ size 8192) (bytes/size f)))
    (is (= (bit-or cl/flag-code 8) (bytes/at f 0x4000)))
    (is (zero? (bytes/at f size)))))

(deftest checksum
  ;; the standard check value for CRC-32
  (is (= 0xCBF43926 (files/crc32 (bytes/from (range 0x31 0x3A))))))

(deftest mesen
  (let [f (files/mesen (example-log) prg 8192)
        crc (files/crc32 prg)
        at #(bytes/at f (+ 9 %))]
    (is (= (+ 9 size 8192) (bytes/size f)))
    (is (= [0x43 0x44 0x4C 0x76 0x32] (mapv #(bytes/at f %) (range 5))))
    (is (= crc (reduce + (map #(* (bytes/at f (+ 5 %)) (nth [1 256 65536 16777216] %)) (range 4)))))
    (testing "code, with no trace of our window bits"
      (is (= 0x01 (at 0x4000) (at 0x4001))))
    (testing "a branch's target, and a jump's"
      (is (= 0x05 (at 0x4002)))
      (is (= 0x0D (at 0x4010))))
    (testing "an interrupt handler counts as a subroutine"
      (is (= 0x09 (at 0x4020))))
    (is (= 0x03 (at 0x4012)))
    (testing "samples have a bit of their own"
      (is (= 0x82 (at 0x4100))))))

(deftest our-table
  (let [lines (str/split-lines (files/table (example-log) rom))]
    (is (= ["# NES code log, version 1" "# rom_sha1: abc123" "# mapper: 0" "# prg_size: 32768" "# frames: 3"
            "offset\tsize\tcpu_address\tseen\tmarks\tcalls"]
           (take 6 lines)))
    (is (= ["8176\t16\t$9FF0\tdata\tindirect_data\t0"
            "8192\t16\t$8000\tdata\tindirect_data\t0"
            "16384\t2\t$C000\tcode\tinstruction,main\t0"
            "16386\t1\t$C002\tcode\tinstruction,main\t0"
            "16387\t2\t$C003\tcode\tinstruction,main\t0"
            "16389\t3\t$C005\tcode\tinstruction,main\t0"
            "16400\t2\t$C010\tcode\tinstruction,subroutine,jump_target,nmi,main\t70000"
            "16402\t1\t$C012\tboth\tinstruction,main\t0"
            "16416\t1\t$C020\tcode\tinstruction,nmi\t0"
            "16640\t16\t$C100\tdata\tsample\t0"]
           (drop 6 lines)))))

(deftest nothing-is-lost
  (let [log (example-log)
        back (files/read-table (files/table log rom))]
    (is (= (bytes/->vec (:flags log)) (bytes/->vec (:flags back))))
    (is (= (bytes/->vec (:extra log)) (bytes/->vec (:extra back))))
    (is (= (bytes/words->vec (:calls log)) (bytes/words->vec (:calls back))))
    (is (= {:frames 3 :rom-sha1 "abc123" :mapper 0} (select-keys back [:frames :rom-sha1 :mapper])))
    (testing "and an empty log is fine too"
      (is (= 0 (:frames (files/read-table (files/table {:flags (bytes/make 16384) :extra (bytes/make 16384)
                                                        :calls (bytes/make-words 16384) :frames 0}
                                                       rom))))))))

(deftest not-ours
  (is (files/table? (files/table (example-log) rom)))
  (is (not (files/table? "offset\tsize")))
  (is (thrown-with-msg? #?(:clj Exception :cljs js/Error) #"version 1"
                        (files/read-table "# NES code log, version 2\n")))
  (is (thrown-with-msg? #?(:clj Exception :cljs js/Error) #"past the end"
                        (files/read-table (str (files/table (example-log) rom) "32767\t2\t$FFFF\tdata\t\t0\n")))))
