(ns nes.rom-suite
  "blargg's test ROMs (test-roms/, see its README) on NES.cljs's own
  console: `npm run test:roms`.

  Every test ROM should pass, apart from the ones in `known-failures`,
  which should fail as described there (so that a fix, or a new way to
  fail, gets noticed). They take a few minutes of emulated time, so they
  have their own build rather than being part of `npm test`."
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [nes.emulator.machine :as machine]
            [nes.test-roms :as t]))

(def ^:private hijacking
  "An NMI that arrives while the CPU is already on its way into a BRK or an
  IRQ takes it over: P and the return address are pushed for one, and the
  CPU goes to the other's handler. Ours finishes the first, then takes the NMI.")

(def known-failures
  "Test ROMs that don't pass yet: the failure code they give, the line of
  their text that says which test failed (an all-in-one ROM gives code 1
  whichever of its tests fails), and why."
  {"ppu_vbl_nmi/10-even_odd_timing.nes"
   {:code 3
    :why (str "The odd frame's skipped dot: on a real PPU, turning drawing on and turning "
              "it off take effect after different delays, and ours treats them the same.")}
   "ppu_vbl_nmi/ppu_vbl_nmi.nes"
   {:code 1 :text "While running test 10 of 10"
    :why "All ten of the single-test ROMs in one: only 10-even_odd_timing fails, as above."}
   "cpu_interrupts_v2/2-nmi_and_brk.nes" {:code 1 :why hijacking}
   "cpu_interrupts_v2/3-nmi_and_irq.nes" {:code 1 :why hijacking}
   "cpu_interrupts_v2/cpu_interrupts.nes"
   {:code 1 :text "While running test 2 of 5"
    :why (str "All five of the single-test ROMs in one, and it stops at the first failure. " hijacking)}
   "mmc3_test_2/6-MMC3_alt.nes"
   {:code 2
    :why (str "There are two revisions of the MMC3, which differ when the line counter "
              "is reloaded with 0. Ours is the later one (Super Mario Bros. 3, Mega Man 3), "
              "which 5-MMC3 checks and passes; this ROM checks the earlier one (Crystalis). "
              "Expected to fail.")}})

(deftest test-roms
  (doseq [[folder files] t/roms
          file files
          :let [rom (str folder "/" file)
                {:keys [result code text frames]}
                (t/run (machine/create {:on-frame (fn [_])}) (t/rom-bytes rom) 3600 (t/result-address folder))
                expected (known-failures rom)]]
    (println (if (= result :passed) "  passed " (str "  " (name result) " #" code)) rom
             (str "(" frames " frames)") (if expected "(known)" ""))
    (testing rom
      (if expected
        (is (and (= [:failed (:code expected)] [result code])
                 (or (nil? (:text expected)) (str/includes? (str text) (:text expected))))
            (str "known failure, expected #" (:code expected) " " (:text expected) ": " (:why expected)
                 "\nbut got " (name result) " #" code ": " text))
        (is (= :passed result) (str "#" code " " text))))))
