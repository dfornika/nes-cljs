(ns nes.inspect.lens-schema
  "What a lens file (see nes.inspect.lens-file) may have in it, as a malli
  schema, and `problems`, which says what's wrong with one.

  It's strict: a misspelled key is an error, an address has to be one that
  a lens can read, and there are limits on how long anything is, so that a
  file can't ask for a list of a billion bytes.

  The page uses it for files that people open (nes.app.lens-files). The
  lenses that come with it are checked by the tests."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [malli.error :as me]
            [nes.inspect.lens-file :as lens-file]))

;; ---------------------------------------------------------------------------
;; Small things

(def ^:private cpu-address
  "RAM, or the cartridge's RAM: what a snapshot has (see nes.inspect.snapshot)."
  [:fn {:error/message "should be an address in RAM ($0000-$1FFF) or the cartridge's RAM ($6000-$7FFF)"}
   #(and (int? %) (or (<= 0 % 0x1FFF) (<= 0x6000 % 0x7FFF)))])

(def ^:private rom-offset
  [:int {:min 0 :max 0xFFFFFF :error/message "should be an offset in the .nes file"}])

(def ^:private byte-value [:int {:min 0 :max 255}])
(def ^:private bit-number [:int {:min 0 :max 7}])
(def ^:private short-text [:string {:max 200}])
(def ^:private sha1
  [:re {:error/message "should be a ROM's SHA-1: 40 digits and small letters a-f"} #"^[0-9a-f]{40}$"])

(defn- distinct-keys
  "A list of [name x] pairs, no name twice."
  [x most]
  [:and [:vector {:min 1 :max most} [:tuple :keyword x]]
   [:fn {:error/message "has two with the same name"} #(or (not (sequential? %)) (empty? %) (apply distinct? (map first %)))]])

(def ^:private in-order [:fn {:error/message "should go up"} (fn [[_ from to]] (<= from to))])

(def ^:private values
  "Some of the values a byte can have."
  [:set {:min 1} [:or byte-value [:and [:tuple [:= :range] byte-value byte-value] in-order]]])

;; A table, or the name of one in :tables
(defn- named-or [table] [:or :keyword table])
(def ^:private names [:map-of byte-value [:or short-text :int]])
(def ^:private runs [:tuple [:= :runs] [:map-of byte-value [:string {:min 1 :max 256}]]])
(def ^:private text-table (named-or [:or [:map-of byte-value short-text] runs]))
(def ^:private name-table (named-or [:or names runs]))
(def ^:private bit-names [:map-of :keyword bit-number])
(def ^:private box [:tuple :int :int [:int {:min 1 :max 256}] [:int {:min 1 :max 240}]])

;; ---------------------------------------------------------------------------
;; Fields (nes.inspect.lens has what each one means)

(def ^:private element
  "The types an :array or a :struct can be made of."
  [:or {:error/message "should be a type of a fixed size, like :u8 or [:enum {0 \"no\" 1 \"yes\"}]"}
   [:enum :u8 :s8 :u16 :u24 :u8.8 :s8.8 :u16.8 :bool]
   [:tuple [:= :enum] name-table]
   [:tuple [:= :enum] name-table short-text]
   [:tuple [:= :bits] bit-names]])

(def ^:private struct-fields
  [:and [:vector {:min 2 :max 256} :any]
   [:fn {:error/message "should be names and types by turns: [:x :u8 :y :u8]"}
    #(and (even? (count %)) (every? keyword? (take-nth 2 %)))]
   [:fn {:error/message "has a type that isn't of a fixed size, like :u8 or [:enum {0 \"no\" 1 \"yes\"}]"}
    (let [ok? (m/validator element)] #(every? ok? (take-nth 2 (rest %))))]])

(defn- fields-at
  "Schemas for each type of field, {type schema}, where an address is an
  `address`, and a field inside another is a `field`."
  [address field]
  (let [at (fn [type & more] (into [:tuple [:= type] address] more))
        field-or-address [:or address field]
        few [:int {:min 1 :max 8}]]
    (merge
     (into {} (for [type [:u8 :s8 :u16 :u24 :u16.8 :u8.8 :s8.8 :bool]] [type (at type)]))
     (into {} (for [type [:bcd :bcd-le :digits :digits-le]] [type (at type few)]))
     {:bits (at :bits bit-names)
      :bit (at :bit bit-number)
      :flags (at :flags [:map-of bit-number short-text] short-text)
      :enum [:or [:tuple [:= :enum] field-or-address name-table]
             [:tuple [:= :enum] field-or-address name-table short-text]]
      :part [:tuple [:= :part] field-or-address bit-number few]
      :split [:and [:vector {:min 3 :max 4} :any] [:cat [:= :split] [:+ address]]]
      :array (at :array [:int {:min 1 :max 0x2000}] element)
      :struct (at :struct struct-fields)
      :text (at :text [:int {:min 1 :max 0x2000}] text-table)
      :adjust [:tuple [:= :adjust]
               [:map {:closed true}
                [:times {:optional true} [:int {:min 1 :max 1000000}]]
                [:divide {:optional true} [:int {:min 1 :max 1000000}]]
                [:plus {:optional true} [:int {:min -1000000 :max 1000000}]]]
               field]
      :sum [:tuple [:= :sum] [:vector {:min 1 :max 16} field]]
      :group [:tuple [:= :group] (distinct-keys field 32)]})))

(defn- table-of
  "A :table, whose fields are `field`s."
  [field]
  [:tuple [:= :table]
   [:map {:closed true}
    [:slots [:or [:int {:min 1 :max 256}]
             [:and [:tuple byte-value byte-value]
              [:fn {:error/message "should be the first slot and the last"} (fn [[from to]] (<= from to))]]]]
    [:every {:optional true} [:int {:min 1 :max 0x1000}]]
    [:in-use {:optional true} field]
    [:empty {:optional true} values]
    [:always {:optional true} [:set byte-value]]
    [:columns (distinct-keys field 32)]]])

(defn- one-of [types]
  (into [:multi {:dispatch #(when (vector? %) (first %))
                 :error/fn (fn [{:keys [value]} _]
                             (if (vector? value)
                               (str "isn't a kind of field that can go here: " (pr-str (first value)))
                               "should be a field, like [:u8 0x0010]"))}]
        types))

(defn- with-tables
  "Fields, and tables of them."
  [address field column]
  (let [table (table-of [:ref column])]
    (assoc (fields-at address [:ref field]) :table table :count [:tuple [:= :count] table])))

(defn- in-a-table
  "Fields that can be in a table."
  [address column]
  (assoc (fields-at address [:ref column])
         :slot [:tuple [:= :slot]]
         :slot-bit [:tuple [:= :slot-bit] address]
         :every [:tuple [:= :every] [:int {:min 1 :max 0x1000}] [:ref column]]))

(def ^:private registry
  {::field (one-of (assoc (with-tables cpu-address ::field ::column)
                          :screen-text [:tuple [:= :screen-text] text-table]
                          :rom [:tuple [:= :rom] [:ref ::rom-field]]))
   ::column (one-of (in-a-table cpu-address ::column))
   ::rom-field (one-of (with-tables rom-offset ::rom-field ::rom-column))
   ::rom-column (one-of (in-a-table rom-offset ::rom-column))})

;; ---------------------------------------------------------------------------
;; Files

(def ^:private place [:map {:closed true} [:low cpu-address] [:high {:optional true} cpu-address]])

(def ^:private objects
  "See nes.inspect.objects."
  [:map {:closed true}
   [:slots [:int {:min 1 :max 64}]]
   [:in-use cpu-address]
   [:type [:tuple cpu-address name-table]]
   [:x place]
   [:y place]
   [:box box]
   [:bytes [:vector {:min 1 :max 256} [:or cpu-address [:tuple cpu-address [:int {:min 1 :max 64}]]]]]
   [:camera {:optional true} [:map {:closed true} [:x {:optional true} place] [:y {:optional true} place]]]
   [:playing {:optional true} [:vector [:tuple cpu-address values]]]
   [:level {:optional true} [:vector cpu-address]]
   [:clock {:optional true} [:vector cpu-address]]
   [:stops {:optional true} [:vector [:tuple cpu-address values byte-value]]]
   [:boxes {:optional true} [:vector [:tuple cpu-address (named-or [:map-of byte-value box])]]]])

(def schema
  "A lens file."
  [:schema {:registry registry}
   [:map {:closed true}
    [:roms [:map-of {:min 1} sha1 short-text]]
    [:tables {:optional true} [:map-of :keyword [:or names runs [:map-of byte-value box]]]]
    [:text-tables {:optional true}
     [:vector [:map {:closed true}
               [:name short-text]
               [:table text-table]
               [:only {:optional true} [:vector sha1]]]]]
    [:lenses [:vector {:min 1 :max 100}
              [:map {:closed true}
               [:name short-text]
               [:doc {:optional true} [:string {:max 1000}]]
               [:fields (distinct-keys [:ref ::field] 1000)]
               [:objects {:optional true} objects]
               [:only {:optional true} [:vector sha1]]]]]]])

(def ^:private explainer (delay (m/explainer schema)))

(def ^:private plainer
  "Plainer words for some of malli's messages."
  (merge me/default-errors
         {::m/missing-key {:error/message {:en "is missing"}}
          ::m/extra-key {:error/message {:en "isn't one of the names that can go here (is it misspelled?)"}}
          ::m/invalid-type {:error/fn {:en (fn [{:keys [schema]} _]
                                             (case (m/type schema)
                                               (:map :map-of) "should be pairs in { }"
                                               (:vector :tuple) "should be a list in [ ]"
                                               :set "should be a set in #{ }"
                                               "isn't right"))}}}))

(defn- where
  "Which part of `file` the path `in` leads to, in words: \"Mario, :power\"."
  [file in]
  (let [[top i k & more] in
        entry (get-in file [top i])
        field (when (= k :fields) (get-in file [top i k (first more)]))]
    (str/join ", " (concat [(if (and (int? i) (:name entry)) (:name entry) (str top))]
                           (cond (and (vector? field) (keyword? (first field))) [(str (first field))]
                                 (int? i) (when k [(str k)])
                                 (some? i) [(pr-str i)])))))

(defn problems
  "What's wrong with `file` (a lens file, read), as a list of strings to show
  somebody, or nil if it's fine."
  [file]
  (if-let [{:keys [errors]} (@explainer file)]
    (vec (distinct (for [{:keys [in] :as e} errors]
                     (str (if (seq in) (where file in) "The file") ": "
                          (or (me/error-message e {:errors plainer}) "isn't right")))))
    ;; to the schema, the name of a table is only a keyword
    (try (lens-file/entries file)
         nil
         (catch #?(:clj Exception :cljs :default) e [(ex-message e)]))))
