(ns nes.inspect.bundled
  "For tests: what's in the lens files that come with NES.cljs."
  (:require [nes.inspect.lens-file :as lens-file]
            [nes.inspect.lenses :as lenses]))

(def ^:private entries (update-vals lenses/files lens-file/entries))

(defn sha1s
  "The ROMs that `game` (a file's name: \"smb\") is for."
  [game]
  (keys (:roms (lenses/files game))))

(defn sha1 [game] (first (sha1s game)))

(defn- lens [game lens-name]
  (or (first (filter #(= lens-name (:name %)) (:lenses (entries game))))
      (throw (ex-info (str "No lens " lens-name " in " game) {}))))

(defn fields [game lens-name] (:fields (lens game lens-name)))
(defn objects [game] (some :objects (:lenses (entries game))))
(defn letters [game table-name]
  (some #(when (= table-name (:name %)) (:table %)) (:text-tables (entries game))))
(defn table [game k] (get-in lenses/files [game :tables k]))
