(ns nes.app.loading
  "Getting a game's bytes into the console: from a file the user picks or
  drops, from a URL (the sample ROMs), from inside a .zip or .gz, and a
  game's names file beside it. Each way ends in nes.app.console/load-bytes!.
  Lens files come in the same ways (and go to nes.app.lens-files)."
  (:require [nes.app.console :as console]
            [nes.app.state :refer [db]]
            [nes.app.lens-files :as lens-files]
            [nes.app.zip :as zip]
            [nes.inspect.debug-info :as debug-info]
            [nes.inspect.lens-file :as lens-file]
            [nes.rom :as rom]))

(defn- strip-gz [name] (.replace name (js/RegExp. "\\.gz$" "i") ""))

;; The last zip file loaded, if it had more than one ROM in it, so the
;; others can be loaded from the Cartridge tab: {:name :bytes :roms}
(defonce ^:private archive (atom nil))

(defn- fail! [message]
  (swap! db assoc :error message))

(defn load-from-archive!
  "Load ROM `entry-name` from the zip loaded last."
  [entry-name]
  (when-let [{:keys [name bytes roms]} @archive]
    (when-let [entry (some #(when (= entry-name (:name %)) %) roms)]
      (-> (zip/extract bytes entry)
          (.then (fn [rom]
                   (console/load-bytes! (last (.split (:name entry) "/")) rom)
                   (when (:rom @db)
                     (swap! db update :rom assoc
                            :archive name
                            :archive-roms (mapv :name roms)
                            :archive-entry (:name entry)))))
          (.catch #(fail! (str "Couldn't unzip " entry-name ": " (ex-message %))))))))

(defn load-any!
  "Load a ROM from `bytes` (a Uint8Array) called `file-name`: a .nes file,
  or a .zip or .gz with one inside."
  [file-name ^js bytes]
  (cond
    (zip/zip? bytes)
    (try
      (let [roms (zip/roms (zip/entries bytes))]
        (if (empty? roms)
          (fail! (str "There's no .nes file in " file-name "."))
          (do (reset! archive {:name file-name :bytes bytes :roms roms})
              (load-from-archive! (:name (first roms))))))
      (catch :default e
        (fail! (str "Couldn't read " file-name ": " (ex-message e)))))

    (zip/gzip? bytes)
    (-> (zip/gunzip bytes)
        (.then #(console/load-bytes! (strip-gz file-name) %))
        (.catch #(fail! (str "Couldn't decompress " file-name ": " (ex-message %)))))

    (zip/other-archive bytes)
    (fail! (str file-name " is a " (zip/other-archive bytes) " archive, which can't be opened here. "
                "Extract the .nes file from it first (or use a .zip)."))

    :else (console/load-bytes! file-name bytes)))

(defn- edn-file? [^js file]
  (some? (re-find #"(?i)\.edn$" (.-name file))))

(defn- use-names!
  "Use the names file called `file-name`, with this `text`, for the game that's in the console."
  [file-name text]
  (let [sha1 (get-in @db [:rom :sha1])
        names (try (debug-info/read-names text) (catch :default _ nil))]
    (if-let [problem (debug-info/problem names sha1)]
      (fail! (str "The names in " file-name " aren't being used: " problem "."))
      (do (debug-info/install! sha1 names)
          ;; (so the inspectors are drawn again, with the names)
          (swap! db #(-> % (assoc-in [:rom :names] file-name) (assoc :error nil)))))))

(defn- use-edn!
  "Use an .edn file that the user opened: the names of a game's variables, or
  a lens file."
  [file-name text]
  (let [x (try (debug-info/read-names text) (catch :default _ nil))
        names? (if (map? x)
                 (and (not (lens-file/lens-file? x)) (or (contains? x :labels) (contains? x :memory)))
                 (re-find #"(?i)\.debug\.edn$" file-name))]
    (cond
      (not names?)
      (let [ok? (lens-files/open! file-name text)
            already-there? (= :lens (:inspector-tab @db))]
        (swap! db assoc :inspector-tab :lens)
        ;; (the tabs may be put away, or further down the page)
        (when-not (or ok? already-there?)
          (fail! (str file-name " isn't being used: the Lens tab says what's wrong with it."))))

      (nil? (:rom @db))
      (fail! (str file-name " has a game's names in it. Open it together with the game's .nes file."))

      :else (use-names! file-name text))))

(defn load-files!
  "Open browser Files (from a file picker or drag-and-drop): a game, which is a
  .nes file, or a .zip or .gz with one inside, and any .edn files. Those can
  be its names file (see nes.inspect.debug-info), and lens files (see
  nes.inspect.lens-file). A names file by itself is for the game that's already
  in the console; a lens file says which game it's for."
  [files]
  (let [edn (filter edn-file? files)
        ^js game (first (remove edn-file? files))]
    (when (or game (seq edn))
      (swap! db assoc :error nil)
      (-> (if game
            (-> (.arrayBuffer game)
                (.then #(load-any! (.-name game) (js/Uint8Array. %))))
            (js/Promise.resolve nil))
          (.then #(js/Promise.all (into-array (map (fn [^js f] (.text f)) edn))))
          (.then (fn [texts]
                   ;; if the game didn't load, the console still has the one before
                   (when-not (and game (:error @db))
                     (doseq [[^js f text] (map vector edn texts)]
                       (use-edn! (.-name f) text)))))
          (.catch #(fail! (str "Couldn't read the file: " (ex-message %))))))))

(defn- fetch!
  "A promise of what's at `url`: (.arrayBuffer response) or (.text response)."
  [url read]
  (-> (js/fetch url)
      (.then (fn [^js resp]
               (if (.-ok resp)
                 (read resp)
                 (throw (js/Error. (str "HTTP " (.-status resp) " for " url))))))))

(defn load-url!
  "Load a ROM from a URL (.nes, .zip or .gz). With `names-url`, also its
  names file (see nes.inspect.debug-info), so the inspectors can use the
  game's own names for its code and variables."
  ([url] (load-url! url nil))
  ([url names-url]
   (-> (js/Promise.all
        #js [(fetch! url #(.arrayBuffer ^js %))
             (if names-url (fetch! names-url #(.text ^js %)) (js/Promise.resolve nil))])
       (.then (fn [^js results]
                (let [bytes (js/Uint8Array. (aget results 0))]
                  ;; the names first, so they're there when the game's first shown
                  (when-let [text (aget results 1)]
                    (debug-info/install! (rom/rom-hash bytes) (debug-info/read-names text)))
                  (load-any! (last (.split url "/")) bytes))))
       (.catch #(swap! db assoc :error (str "Couldn't fetch " url ": " (ex-message %)))))))
