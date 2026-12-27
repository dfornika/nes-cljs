(ns nes.rom-test
  (:require [nes.bytes :as bytes]
            [clojure.test :refer [deftest is testing]]
            [nes.rom :as rom]))

(defn- header-bytes
  "A byte array holding a 16-byte iNES header with the given bytes 4-7."
  [prg chr flags6 flags7]
  (bytes/from (concat [0x4E 0x45 0x53 0x1A prg chr flags6 flags7]
                      (repeat 8 0))))

(deftest rejects-non-ines
  (is (nil? (rom/parse-header (bytes/make 16))))
  (is (nil? (rom/parse-header (bytes/from [0x4E 0x45 0x53])))))

(deftest parses-nrom-header
  (let [h (rom/parse-header (header-bytes 2 1 0x01 0x00))]
    (is (= 2 (:prg-banks h)))
    (is (= 32768 (:prg-size h)))
    (is (= 8192 (:chr-size h)))
    (is (false? (:chr-ram? h)))
    (is (= 0 (:mapper h)))
    (is (= :vertical (:mirroring h)))))

(deftest parses-mapper-number-across-two-bytes
  (testing "MMC3 (mapper 4): low nibble in flags 6"
    (is (= 4 (:mapper (rom/parse-header (header-bytes 8 16 0x40 0x00))))))
  (testing "mapper 66: high nibble from flags 7, low nibble from flags 6"
    (is (= 66 (:mapper (rom/parse-header (header-bytes 2 4 0x20 0x40)))))))

(defn- signed
  "A header whose bytes from 7 on are `text`."
  [flags6 text]
  (bytes/from (take 16 (concat [0x4E 0x45 0x53 0x1A 8 16 flags6]
                               (map #?(:clj int :cljs #(.charCodeAt % 0)) text)
                               (repeat 0)))))

(deftest scribbled-headers
  (testing "\"DiskDude!\" isn't part of the mapper number"
    (is (= [0 1 2 3 7] (map #(:mapper (rom/parse-header (signed % "DiskDude!"))) [0x00 0x10 0x20 0x30 0x70]))))
  (testing "nor is anyone else's signature"
    (is (= 3 (:mapper (rom/parse-header (signed 0x30 "DisNi0330")))))
    (is (= 2 (:mapper (rom/parse-header (signed 0x20 "P11Ni0330"))))))
  (testing "but a clean flags 7 is believed, and so is an NES 2.0 header's"
    (is (= 66 (:mapper (rom/parse-header (signed 0x20 "@")))))
    (let [h (rom/parse-header (bytes/from [0x4E 0x45 0x53 0x1A 8 16 0x20 0x48 0 0 0 0 1 0 0 1]))]
      (is (= [66 true] [(:mapper h) (:nes2? h)])))))

(deftest flags
  (let [h (rom/parse-header (header-bytes 1 0 0x0A 0x00))]
    (is (:chr-ram? h))
    (is (:battery? h))
    (is (= :four-screen (:mirroring h)))))
