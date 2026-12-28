(ns nes.inspect.lenses
  "The lenses that come with NES.cljs: the files in resources/nes/lenses, one
  for each game (see nes.inspect.lens-file). Requiring this namespace
  registers them.

  In the browser they're part of the compiled code: shadow-cljs puts each
  file's text in as a string, and compiles this again when one changes. To
  add a game, add its file to `texts`."
  (:require #?@(:clj [[clojure.java.io :as io]]
                :cljs [[shadow.resource :as resource]])
            [nes.inspect.lens-file :as lens-file]))

#?(:clj (defn- text [path] (slurp (io/resource path))))

(def texts
  "{file name, its text}"
  ;; (resource/inline is a macro: it needs each path written out)
  #?(:clj (into {} (for [game ["batman" "castlevania" "croom" "final-fantasy" "megaman2" "megaman3" "metroid"
                               "ninja-gaiden" "ninja-gaiden-2" "punch-out" "smb" "smb2" "smb3" "zelda"]]
                     [game (text (str "nes/lenses/" game ".edn"))]))
     :cljs {"batman" (resource/inline "nes/lenses/batman.edn")
            "castlevania" (resource/inline "nes/lenses/castlevania.edn")
            "croom" (resource/inline "nes/lenses/croom.edn")
            "final-fantasy" (resource/inline "nes/lenses/final-fantasy.edn")
            "megaman2" (resource/inline "nes/lenses/megaman2.edn")
            "megaman3" (resource/inline "nes/lenses/megaman3.edn")
            "metroid" (resource/inline "nes/lenses/metroid.edn")
            "ninja-gaiden" (resource/inline "nes/lenses/ninja-gaiden.edn")
            "ninja-gaiden-2" (resource/inline "nes/lenses/ninja-gaiden-2.edn")
            "punch-out" (resource/inline "nes/lenses/punch-out.edn")
            "smb" (resource/inline "nes/lenses/smb.edn")
            "smb2" (resource/inline "nes/lenses/smb2.edn")
            "smb3" (resource/inline "nes/lenses/smb3.edn")
            "zelda" (resource/inline "nes/lenses/zelda.edn")}))

(def files
  "{file name, what's in it}"
  (update-vals texts lens-file/read-text))

(run! lens-file/install! (vals files))
