(ns nes.bench.save-state-bench
  "What a save state for every frame costs: `npm run bench:saves`. Not a
  test. For each game, plays it (with some buttons pressed) and prints how
  long a save and a restore take, and how much memory a minute of states
  needs, as data and as the heap really grows.

  Plays Star Run, or the .nes files named in ROMS (separated by colons)."
  (:require [cljs.test :refer [deftest is]]
            [clojure.string :as str]
            [nes.emulator :as emu]
            [nes.machine :as machine]
            [nes.save-state :as ss]))

(def ^:private fs (js/require "fs"))
(def ^:private frames 3600)

(defn- now [] (js/performance.now))

(defn- memory-in-use []
  (js/gc)
  (js/gc)
  (let [m (js/process.memoryUsage)] (+ (.-heapUsed m) (.-external m))))

(defn- buttons-at
  "Start now and then to get into a game, then run and jump about."
  [n]
  (cond
    (< n 900) (if (< (mod n 90) 5) #{:start} #{})
    (< (mod n 240) 160) (if (< (mod n 50) 20) #{:right :a} #{:right})
    :else (if (< (mod n 30) 6) #{:left :b} #{:left})))

(defn- frame! [m n]
  (let [held (buttons-at n)]
    (doseq [b emu/buttons] (machine/button! m 1 b (contains? held b))))
  (machine/frame! m))

(defn- measure [file]
  (let [m (machine/create (js/Uint8Array. (.readFileSync fs file)))
        _ (dotimes [n 900] (frame! m n))
        before (memory-in-use)
        states #js []
        saving (volatile! 0)
        t0 (now)]
    (dotimes [k frames]
      (frame! m (+ 900 k))
      (let [t (now)]
        (.push states (ss/save m {:since (when (pos? k) (aget states (dec k))) :picture? false}))
        (vswap! saving + (- (now) t))))
    (let [all (- (now) t0)
          grown (- (memory-in-use) before)
          t (now)
          _ (dotimes [i 1000] (ss/restore! m (aget states (- frames 1 i))))
          restoring (- (now) t)]
      (println (str "BENCH " (last (str/split file #"/"))
                    " | frame " (.toFixed (/ (- all @saving) frames) 2) " ms"
                    " | save " (.toFixed (/ @saving frames) 3) " ms"
                    " | restore " (.toFixed (/ restoring 1000) 3) " ms"
                    " | one state " (.toFixed (/ (ss/size [(aget states 0)]) 1024) 1) " KB"
                    " | with its picture " (.toFixed (/ (ss/size [(ss/save m)]) 1024) 1) " KB"
                    " | a minute " (.toFixed (/ (ss/size states) 1048576) 1) " MB of data, "
                    (.toFixed (/ grown 1048576) 1) " MB of heap")))))

(deftest bench
  (doseq [f (str/split (or (.. js/process -env -ROMS) "resources/public/roms/cartridj/star-run.nes") #":")]
    (measure f))
  (is true))
