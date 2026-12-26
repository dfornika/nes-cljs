(ns nes.cpu.mnemonics
  "The 6502's instructions as numbers, so nes.cpu.core can pick what to do
  for one quickly, while its source still says :lda.

  `(case-of n :lda ... :ldx ...)` is a `case` on an instruction's number,
  written with its mnemonic. The numbers are filled in when the code is
  compiled. (A `case` on keywords works, but in ClojureScript it compares
  names one after another, and with 70-odd instructions that takes a while.
  With small whole numbers it's a jump straight to the right place.)"
  #?(:cljs (:require-macros [nes.cpu.mnemonics]))
  (:require [zeropage.opcodes :as ops]))

(def numbers
  "Each mnemonic's number, from 1. (0 is for opcodes that aren't instructions.)"
  (into {} (map-indexed (fn [i m] [m (inc i)])
                        (sort (distinct (map :mnemonic (vals ops/all-opcodes)))))))

#?(:clj
   (defmacro case-of
     "Evaluate the expression that goes with the mnemonic whose number is `n`."
     [n & clauses]
     `(case (int ~n)
        ~@(mapcat (fn [[mnemonic expr]]
                    [(or (numbers mnemonic)
                         (throw (ex-info (str "Not an instruction: " mnemonic) {:mnemonic mnemonic})))
                     expr])
                  (partition 2 clauses)))))
