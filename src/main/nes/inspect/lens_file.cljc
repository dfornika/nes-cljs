(ns nes.inspect.lens-file
  "Lens files: everything we know about where a game keeps things, as EDN.

  The ones that come with NES.cljs are in resources/nes/lenses. A file is
  only data. Reading one never runs any code, so it doesn't matter who
  wrote it. It looks like this:

    {:roms   {\"facee9c5...\" \"Super Mario Bros. (World)\"}   ; SHA-1s (see nes.rom/rom-hash)
     :tables {:enemies {6 \"Goomba\" 0x0D \"Piranha Plant\"}
              :letters [:runs {0x00 \"0123456789ABC\" 0x24 \" \"}]}
     :text-tables [{:name \"Letters\" :table :letters}]    ; see nes.inspect.text-table
     :lenses [{:name \"Enemies\"
               :doc  \"What's about\"
               :fields [[:first-one [:enum 0x0016 :enemies]]]
               :objects {...}}]}                         ; see nes.inspect.objects

  :fields are as in nes.inspect.lens (all but :fn), and are shown in the order
  they're in. nes.inspect.lens-schema can say what's wrong with a file.

  A few things are for making files shorter, and are filled in here:
  - A keyword in place of a table (of names, letters or boxes) means the one
    called that in :tables.
  - [:runs {0x0A \"ABC\"}] is a table with a letter for each number from 0x0A:
    {0x0A \"A\" 0x0B \"B\" 0x0C \"C\"}.
  - In a set of values, [:range 1 255] is all of the numbers from 1 to 255.

  A lens or text table with :only [\"facee9c5...\"] is for just some of the
  file's ROMs."
  (:require #?@(:clj [[clojure.edn :as edn]]
                :cljs [[cljs.tools.reader.edn :as edn]
                       [cljs.tools.reader.reader-types :as reader-types]])
            [clojure.string :as str]
            [nes.inspect.lens :as lens]
            [nes.inspect.text-table :as text-table]))

(defn read-text
  "A lens file's text, read. Throws if it isn't EDN. (In the browser, the
  message says which line went wrong.)"
  [text]
  #?(:clj (edn/read-string text)
     :cljs (edn/read {:eof nil} (reader-types/indexing-push-back-reader text))))

(defn lens-file?
  "Does `x`, some EDN that's been read, look like it's meant to be a lens
  file? (Whether it's a good one is for nes.inspect.lens-schema to say.)"
  [x]
  (and (map? x) (or (contains? x :lenses) (contains? x :roms))))

;; ---------------------------------------------------------------------------
;; Filling in

(defn- runs? [x] (and (vector? x) (= :runs (first x))))

(defn- run-out
  "[:runs {from \"letters\"}] as a map of number -> letter."
  [[_ runs]]
  (into {} (for [[from text] runs, [i letter] (map-indexed vector text)]
             [(+ from i) (str letter)])))

(defn- the-table
  "`x`, a table or the name of one in `tables`, as a map."
  [tables x]
  (let [t (if (keyword? x)
            (or (get tables x)
                (throw (ex-info (str "There's nothing called " x " in :tables") {:table x})))
            x)]
    (if (runs? t) (run-out t) t)))

(defn- the-values
  "A set of numbers and [:range from to]s, as numbers."
  [values]
  (into #{} (mapcat #(if (vector? %) (let [[_ from to] %] (range from (inc to))) [%])) values))

(declare fill-in)

(defn- fill-in-pairs [tables pairs]
  (mapv (fn [[k spec]] [k (fill-in tables spec)]) pairs))

(defn- fill-in
  "Field `spec` (or the type of an :array's elements) with its tables in it."
  [tables spec]
  (if-not (vector? spec)
    spec
    (let [[type & args] spec
          arg (fn [x] (cond (or (keyword? x) (runs? x)) (the-table tables x)
                            (vector? x) (fill-in tables x)
                            :else x))]
      (case type
        :array (update spec 3 #(fill-in tables %))
        :struct (update spec 2 (fn [fields] (vec (mapcat (fn [[k t]] [k (fill-in tables t)]) (partition 2 fields)))))
        :group [:group (fill-in-pairs tables (first args))]
        :sum [:sum (mapv #(fill-in tables %) (first args))]
        :table [:table (let [{:keys [in-use empty] :as t} (first args)]
                         (cond-> (update t :columns #(fill-in-pairs tables %))
                           in-use (update :in-use #(fill-in tables %))
                           empty (update :empty the-values)))]
        (into [type] (map arg) args)))))

(defn- fill-in-objects [tables {:keys [boxes playing stops] :as objects}]
  (cond-> (update-in objects [:type 1] #(the-table tables %))
    boxes (update :boxes (partial mapv (fn [[addr table]] [addr (the-table tables table)])))
    playing (update :playing (partial mapv (fn [[addr values]] [addr (the-values values)])))
    stops (update :stops (partial mapv (fn [[addr values go]] [addr (the-values values) go])))))

(defn entries
  "What's in lens file `file`, ready to register: {:lenses [...]
  :text-tables [...]}, one of each for every ROM it's for."
  [{:keys [roms tables lenses text-tables]}]
  (let [for-each-rom (fn [xs f]
                       (vec (for [rom (keys roms)
                                  {:keys [only] :as x} xs
                                  :when (or (nil? only) (some #{rom} only))]
                              (assoc (f (dissoc x :only)) :rom rom))))]
    {:lenses (for-each-rom lenses (fn [{:keys [objects] :as l}]
                                    (cond-> (update l :fields #(fill-in-pairs tables %))
                                      objects (assoc :objects (fill-in-objects tables objects)))))
     :text-tables (for-each-rom text-tables (fn [t] (update t :table #(the-table tables %))))}))

(defn install!
  "Use what's in lens file `file` (see `read-text`): its games join the known
  ones, and its lenses and text tables are registered for them. `file-name`
  is for a file that the user opened: `remove!` takes it away again."
  ([file] (install! file nil))
  ([{:keys [roms] :as file} file-name]
   (let [{:keys [lenses text-tables]} (entries file)   ; (first, as it throws if something's missing)
         from-file #(cond-> % file-name (assoc :file file-name))]
     (doseq [[sha1 title] roms] (lens/game! sha1 title file-name))
     (run! (comp text-table/register! from-file) text-tables)
     (run! (comp lens/register! from-file) lenses))))

(defn remove!
  "Stop using what's in the user's file called `file-name`."
  [file-name]
  (lens/forget-file! file-name)
  (text-table/forget-file! file-name))

;; ---------------------------------------------------------------------------
;; Starting one

(defn starter
  "The text of a lens file for somebody to start from: one lens for the ROM
  with this `sha1`, a game called `title`."
  [sha1 title]
  (str/join "\n"
            [";; A lens file for NES.cljs. Everything after a ; is a comment."
             ";; How to write one: https://dfornika.github.io/nes-cljs/lenses.html"
             ""
             ";; Which game it's for: the ROM's SHA-1, and what to call it"
             (str "{:roms {" (pr-str sha1) " " (pr-str title) "}")
             ""
             " :lenses"
             " [{:name \"My lens\""
             "   :doc \"What it shows.\""
             "   :fields"
             "   [;; Each line is a name, and where to find it: change these to"
             "    ;; places you've found, open the file again, and see."
             "    [:a-number [:u8 0x0010]]"
             "    [:yes-or-no [:bool 0x0011]]"
             "    [:one-of-a-few [:enum 0x0012 {0 \"title\" 1 \"playing\" 2 \"game over\"}]]]}]}"
             ""]))
