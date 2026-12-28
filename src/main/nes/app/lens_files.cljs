(ns nes.app.lens-files
  "Lens files that the user has opened (see nes.inspect.lens-file): checking
  them, using them, and remembering them until the next visit.

  They can be from anybody: a file is only read as data, and isn't used
  unless nes.inspect.lens-schema has nothing to say against it."
  (:require [clojure.string :as str]
            [reagent.core :as r]
            [nes.app.state :refer [db]]
            [nes.inspect.lens :as lens]
            [nes.inspect.lens-file :as lens-file]
            [nes.inspect.lens-schema :as lens-schema]))

(def ^:private storage-key "nes-cljs.lens-files")

(def ^:private most-text
  "The longest file to open, in characters. (The longest of ours is about 20,000.)"
  500000)

(def ^:private most-problems "How many to list: one mistake can make many." 12)

;; The files in use, in the order they were opened:
;; [{:name "mine.edn" :text "..." :roms {sha1 title}} ...]
(defonce opened (r/atom []))

;; What's wrong with a file that isn't being used, to show the user:
;; {:name "mine.edn" :problems ["..." ...] :before? true if the one of that
;; name from before is still in use}, or nil
(defonce refused (r/atom nil))

(defn- remember!
  "Keep the opened files for the next visit. (If there's no room, or
  the browser won't, they're only for this one.)"
  []
  (try (.setItem js/localStorage storage-key
                 (js/JSON.stringify (clj->js (map #(select-keys % [:name :text]) @opened))))
       (catch :default _ nil)))

(defn- check
  "`text` as {:file ...} if it's a good lens file, or {:problems [...]}."
  [text]
  (if (> (count text) most-text)
    {:problems ["It's too long to be a lens file."]}
    (try
      (let [file (lens-file/read-text text)
            problems (lens-schema/problems file)]
        (if (seq problems)
          {:problems (if (> (count problems) most-problems)
                       (conj (vec (take most-problems problems))
                             (str "...and " (- (count problems) most-problems) " more"))
                       problems)}
          {:file file}))
      ;; (not EDN, or nested so deeply that we ran out of stack)
      (catch :default e
        {:problems [(str "It can't be read. " (ex-message e))]}))))

(defn- use! [file-name text {:keys [roms] :as file}]
  (lens-file/remove! file-name)
  (lens-file/install! file file-name)
  ;; last, even if it was open already: the last one opened is the one that's
  ;; used, if two have lenses of the same name (see nes.inspect.lens/lenses-for)
  (swap! opened (fn [files]
                  (conj (vec (remove #(= file-name (:name %)) files))
                        {:name file-name :text text :roms roms}))))

(defn fits?
  "Is opened file `entry` for the game in the console?"
  [{:keys [roms]}]
  (let [{:keys [sha1 treat-as]} (:rom @db)]
    (or (contains? roms sha1) (contains? roms treat-as))))

(defn open!
  "Use the lens file called `file-name`, with this `text`, in place of any of
  that name that's open. If there's something wrong with it, it isn't used,
  and `refused` says why. Returns true if it's in use."
  [file-name text]
  (let [{:keys [file problems]} (check text)]
    (if problems
      (do (reset! refused {:name file-name :problems problems
                           :before? (boolean (some #(= file-name (:name %)) @opened))})
          false)
      (do (use! file-name text file)
          (reset! refused nil)
          (remember!)
          ;; show one of its lenses, unless one is showing already
          (let [theirs (filter #(= file-name (:file %)) (lens/lenses-for (:rom @db)))]
            (when (and (seq theirs) (not-any? #(= (:lens-name @db) (:name %)) theirs))
              (swap! db assoc :lens-name (:name (first theirs)))))
          true))))

(defn close!
  "Stop using the file called `file-name`."
  [file-name]
  (lens-file/remove! file-name)
  (swap! opened (fn [files] (vec (remove #(= file-name (:name %)) files))))
  (remember!))

(defn dismiss! "Stop showing what's wrong." [] (reset! refused nil))

(defn restore!
  "Open the files that were open at the end of the last visit."
  []
  (doseq [{:keys [name text]} (try (js->clj (js/JSON.parse (.getItem js/localStorage storage-key)) :keywordize-keys true)
                                   (catch :default _ nil))
          :when (and (string? name) (string? text))
          :let [{:keys [file problems]} (check text)]]
    (if problems
      ;; (it was all right then, so the format must have changed)
      (reset! refused {:name name :problems problems})
      (use! name text file))))

(defn download!
  "Give the user `text` as a file."
  [file-name text]
  (let [url (js/URL.createObjectURL (js/Blob. #js [text] #js {:type "application/edn"}))
        a (js/document.createElement "a")]
    (set! (.-href a) url)
    (set! (.-download a) file-name)
    (.click a)
    (js/setTimeout #(js/URL.revokeObjectURL url) 1000)))

(defn file-name-for
  "A name for a lens file about `x` (a game, or a lens): \"Mega Man 2.nes\"
  gives \"mega-man-2.lens.edn\"."
  [x]
  (let [words (-> (str x) (str/replace #"(?i)\.nes$" "") str/lower-case
                  (str/replace #"[^a-z0-9]+" "-") (str/replace #"^-|-$" ""))]
    (str (if (seq words) words "my") ".lens.edn")))
