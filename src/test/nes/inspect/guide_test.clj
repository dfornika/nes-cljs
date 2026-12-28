(ns nes.inspect.guide-test
  "The examples in the guide to writing lenses (resources/public/lenses.html)
  have to be right. (On the JVM only, as it reads the file.)"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [nes.inspect.lens-file :as lens-file]
            [nes.inspect.lens-schema :as lens-schema]))

(def ^:private page
  (str/replace (slurp (io/resource "public/lenses.html")) #"(?s)<!--.*?-->" ""))

(defn- examples
  "What's in each <`tag` class=`class`> of the page, read as EDN."
  [tag class]
  (for [[_ html] (re-seq (re-pattern (str "(?s)<" tag " class=\"" class "\"[^>]*>(.*?)</" tag ">")) page)]
    (lens-file/read-text (-> html
                             (str/replace "&lt;" "<") (str/replace "&gt;" ">")
                             (str/replace "&quot;" "\"") (str/replace "&amp;" "&")))))

(defn- file-of [lens]
  {:roms {(apply str (repeat 40 "1")) "A game"} :lenses [lens]})

(defn- lens-of [field]
  {:name "Example" :fields [[:example field]]})

(defn- in-a-table [column]
  [:table {:slots 1 :columns [[:example column]]}])

(deftest examples-are-right
  (testing "whole files"
    (is (= 4 (count (examples "pre" "file"))))
    (doseq [file (examples "pre" "file")]
      (is (nil? (lens-schema/problems file)))))
  (testing "lenses"
    (is (= 5 (count (examples "pre" "lens"))))
    (doseq [lens (examples "pre" "lens")]
      (is (nil? (lens-schema/problems (file-of lens))) (:name lens))))
  (testing "fields"
    (doseq [field (examples "code" "field")]
      (is (nil? (lens-schema/problems (file-of (lens-of field)))) (pr-str field)))
    (doseq [column (examples "code" "column")]
      (is (nil? (lens-schema/problems (file-of (lens-of (in-a-table column))))) (pr-str column)))))

(deftest nothing-is-left-out
  (testing "there's an example of every kind of field that a file can have"
    (let [kinds (set (for [[_ [_ _ & types]] @#'lens-schema/registry, [type] types] type))
          shown (set (filter keyword? (tree-seq coll? seq (map #(examples (first %) (second %))
                                                               [["pre" "file"] ["pre" "lens"] ["code" "field"] ["code" "column"]]))))]
      (is (< 25 (count kinds)))
      (is (empty? (remove shown kinds))))))

(deftest links-inside-the-page
  (doseq [[_ id] (re-seq #"href=\"#([^\"]+)\"" page)]
    (is (str/includes? page (str "id=\"" id "\"")) id)))
