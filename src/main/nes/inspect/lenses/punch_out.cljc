(ns nes.inspect.lenses.punch-out
  "Lenses for Mike Tyson's Punch-Out!!, Nintendo, 1987, and Punch-Out!!,
  the 1990 version with Mr. Dream.

  Addresses from the Data Crystal wiki's RAM map (content under the GNU
  Free Documentation License 1.2), and from a commented disassembly:
  - https://datacrystal.tcrf.net/wiki/Mike_Tyson's_Punch-Out!!/RAM_map
  - https://github.com/nmikstas/mike-tysons-punch-out-disassembly

  Not yet checked against the game running in this emulator. The
  disassembly is of the Mike Tyson version; the wiki's map covers both.

  Health, for both fighters, is kept three times: the number punches
  change, the number it's being changed to match, and the bar on the
  screen catching up. The first is the one here. It's 96 when full."
  (:require [nes.inspect.lens :as lens]))

(def games
  {"339eb36acbbbec96c8d177f0265253a5764cc1fb" "Mike Tyson's Punch-Out!! (Japan, USA)"
   "b6f6bd9d78cdd264a117d4b647aee3309993e9a9" "Mike Tyson's Punch-Out!! (Japan, USA) (Rev 1)"
   "fa6222e73f910010b9cacf023d575e7e7b94e84a" "Punch-Out!! (USA)"})

(def ^:private matches
  {0 "Glass Joe" 1 "Von Kaiser" 2 "Piston Honda" 3 "Don Flamenco" 4 "King Hippo" 5 "Great Tiger" 6 "Bald Bull"
   7 "Piston Honda, again" 8 "Soda Popinski" 9 "Bald Bull, again" 0x0A "Don Flamenco, again" 0x0B "Mr. Sandman"
   0x0C "Super Macho Man" 0x0D "Mike Tyson or Mr. Dream"})

;; The count goes up by one a number, starting from here (the tiles of the
;; referee's speech bubble)
(def ^:private counts (zipmap (range 0x9A 0xA3) (range 1 10)))

(def little-mac
  [[:health [:u8 0x0391]]
   [:health-can-be [:u8 0x0397]]
   [:hearts [:digits 0x0323 2]]
   [:stars [:u8 0x0342]]
   [:can-punch [:bool 0x00BC]]
   [:punch [:enum 0x0074 {0 "right, to the face" 1 "left, to the face" 2 "right, to the body" 3 "left, to the body"
                          0x80 "star punch"}]]
   [:punch-damage [:u8 0x0075]]
   [:defending [:enum 0x0076 {0 "no" 0xFF "dodging" 0x08 "blocking" 0x80 "ducking"}]]
   [:knocked-down-this-round [:u8 0x03C9]]
   [:knocked-down-this-fight [:u8 0x03D0]]
   [:fights-lost [:u8 0x000A]]])

(def opponent
  [[:opponent [:enum 0x0001 matches]]
   [:health [:u8 0x0398]]
   [:punching [:bool 0x0097]]
   [:punching-side [:enum 0x00B4 {0 "Mac's left" 1 "Mac's right"}]]
   [:punch-damage [:u8 0x00B5]]
   [:open-to-punches-for [:u8 0x04FD]]
   [:reaction-time [:u8 0x05B8]]
   ;; taken off the damage of each kind of punch
   [:guard [:struct 0x00B6 [:right-face :u8 :left-face :u8 :right-body :u8 :left-body :u8]]]
   [:combo-hits-left [:u8 0x004B]]
   [:combo-time-left [:u8 0x004A]]
   [:punches-until-a-star [:u8 0x0347]]
   [:will-get-up-on [:enum 0x00C4 counts]]
   [:knocked-down-this-round [:u8 0x03CA]]
   [:knocked-down-this-fight [:u8 0x03D1]]])

(def fight
  [[:round [:u8 0x0006]]
   [:minute [:u8 0x0302]]
   [:seconds [:digits 0x0304 2]]
   [:clock [:enum 0x0301 {0 "running" 1 "stopped" 2 "flashing"}]]
   [:points [:digits 0x03E8 6]]
   [:last-hit-by [:enum 0x03D2 {0 "nobody" 0x81 "Mac" 0x82 "the opponent"}]]
   [:on-the-floor [:enum 0x0005 {0 "nobody" 1 "the opponent" 2 "Mac"}]]
   [:the-count [:enum 0x00C2 counts]]
   [:frame-counter [:u8 0x001E]]])

(doseq [[rom title] games]
  (lens/game! rom title)
  (lens/register! {:rom rom :name "Little Mac" :fields little-mac
                   :doc "Mac's health (96 is full), hearts and stars. Give him three stars."})
  (lens/register! {:rom rom :name "Opponent" :fields opponent
                   :doc "Who Mac's fighting: health (96 is full), punches, and when to hit back."})
  (lens/register! {:rom rom :name "Fight" :fields fight
                   :doc "The round, the clock and the points."}))
