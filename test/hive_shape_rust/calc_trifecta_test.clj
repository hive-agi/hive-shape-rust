(ns hive-shape-rust.calc-trifecta-test
  "Golden + property + mutation over the CALCULATION stratum.

   That stratum can carry all three arms because it is pure fns of pure data
   held by real vars: the mutation arm rebinds a var root, so a local or a
   lambda cannot be a subject. Every mutant here answers WITHOUT calling the
   fn it replaces, which is what makes a surviving mutant mean the assertions
   are decorative rather than that the mutant was a synonym.

   Never run the mutation arm in parallel: it mutates global var roots."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-rust.calc.cargo :as cargo]
            [hive-shape-rust.calc.ids :as ids]
            [hive-shape-rust.calc.lines :as lines]
            [hive-shape-rust.policy.kind :as kind]
            [hive-shape-rust.vocab :as vocab]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-line
  (gen/elements ["" "    " "use std::fmt;" "pub fn f() {" "    a + b" "}"
                 "// a comment" "struct S;"]))

(def gen-source
  (gen/fmap #(str/join "\n" %) (gen/vector gen-line 0 10)))

(def gen-ident
  (gen/fmap #(str "n" %) (gen/choose 0 5)))

(def gen-decl
  (gen/fmap (fn [[m c n]] {:id (ids/mint m c n)})
            (gen/tuple (gen/elements ["src.lib" "src.store"])
                       (gen/elements ["" "Memory" "Memory#Store"])
                       gen-ident)))

;; =============================================================================
;; Golden + mutation: the answers locked once, then held
;; =============================================================================

(deftrifecta slice-trifecta hive-shape-rust.calc.lines/slice
  {:golden-path "test/golden/edn/lines-slice.edn"
   :apply? true
   :cases {:middle ["a\nb\nc\nd" 2 3]
           :whole ["a\nb\nc" 1 3]
           :single ["a\nb\nc" 2 2]
           :past-end ["a\nb" 1 99]
           :before-start ["a\nb" 0 0]
           :inverted ["a\nb\nc" 3 1]
           :empty-source ["" 1 1]}
   :gen (gen/tuple gen-source (gen/choose -1 6) (gen/choose -1 12))
   :num-tests 150
   :mutations [["always-empty" (fn [_ _ _] "")]
               ["drops-the-last-line" (fn [s a b]
                                        (let [ls (vec (str/split (str s) #"\n" -1))]
                                          (str/join "\n" (subvec ls
                                                                 (max 0 (dec a))
                                                                 (max (max 0 (dec a))
                                                                      (min (count ls) (dec b)))))))]
               ["off-by-one-start" (fn [s a b]
                                     (let [ls (vec (str/split (str s) #"\n" -1))]
                                       (str/join "\n" (subvec ls
                                                              (max 0 a)
                                                              (min (count ls) (max (max 0 a) b))))))]]})

(deftrifecta mint-trifecta hive-shape-rust.calc.ids/mint
  {:golden-path "test/golden/edn/ids-mint.edn"
   :apply? true
   :cases {:free ["src.store" "" "save"]
           :inherent ["src.store" "Memory" "save"]
           :trait-impl ["src.store" "Memory#Store" "save"]
           :impl-block ["src.store" "" "impl:Memory"]
           :blank-module ["" "" "save"]}
   :gen (gen/tuple (gen/elements ["src.lib" "src.store" ""])
                   (gen/elements ["" "Memory" "Memory#Store"])
                   gen-ident)
   :num-tests 150
   :mutations [["drops-the-container" (fn [m _ n] (str m "/" n))]
               ["separator-swap" (fn [m c n] (if (str/blank? c)
                                               (str m "/" n)
                                               (str m "/" c "/" n)))]
               ["always-constant" (fn [_ _ _] "x/y")]]})

(deftrifecta resolve-edition-trifecta hive-shape-rust.calc.cargo/resolve-edition
  {:golden-path "test/golden/edn/cargo-resolve-edition.edn"
   :apply? true
   :cases {:own-edition ["[package]\nedition = \"2018\"\n" nil]
           :defers-to-workspace ["[package]\nedition.workspace = true\n"
                                 "[workspace.package]\nedition = \"2024\"\n"]
           :defers-but-no-workspace ["[package]\nedition.workspace = true\n" nil]
           :silent-crate ["[package]\nname = \"x\"\n" nil]
           :silent-crate-in-workspace ["[package]\nname = \"x\"\n"
                                       "[workspace.package]\nedition = \"2024\"\n"]
           :nothing-at-all [nil nil]
           :commented-out ["[package]\n# edition = \"2015\"\nname = \"x\"\n" nil]}
   :gen (gen/tuple (gen/elements [nil "" "[package]\nedition = \"2018\"\n"
                                  "[package]\nedition.workspace = true\n"
                                  "[package]\nname = \"x\"\n"])
                   (gen/elements [nil "" "[workspace.package]\nedition = \"2024\"\n"]))
   :num-tests 150
   :mutations [["always-2015" (fn [_ _] "2015")]
               ["ignores-the-workspace" (fn [c _] (let [e (cargo/package-edition c)]
                                                    (if (string? e) e cargo/default-edition)))]
               ["leaks-the-keyword" (fn [c _] (or (cargo/package-edition c)
                                                  cargo/default-edition))]]})

(deftrifecta tag->kind-trifecta hive-shape-rust.policy.kind/tag->kind
  {:golden-path "test/golden/edn/kind-tag.edn"
   :cases {:item-fn "Item::Fn"
           :impl-fn "ImplItem::Fn"
           :trait-fn "TraitItem::Fn"
           :foreign-fn "ForeignItem::Fn"
           :item-struct "Item::Struct"
           :item-impl "Item::Impl"
           :item-use "Item::Use"
           :item-mod "Item::Mod"
           :verbatim "Item::Verbatim"
           :nonsense "Expr::Binary"
           :bare "Fn"}
   :gen (gen/elements (vec vocab/declaration-tags))
   :num-tests 150
   :mutations [["always-unknown" (fn [_] :rust/unknown)]
               ["ignores-the-enum" (fn [t] (keyword "rust" (str/lower-case (kind/suffix t))))]
               ["nil-for-unknown" (fn [t] (when (str/starts-with? (str t) "Item::")
                                            :rust/unknown))]]})

;; =============================================================================
;; Laws: what must hold for every input, not just the locked ones
;; =============================================================================

(defspec slice-is-a-substring-of-its-source 200
  (prop/for-all [s gen-source
                 a (gen/choose -1 8)
                 b (gen/choose -1 12)]
    (str/includes? s (lines/slice s a b))))

(defspec splicing-a-slice-back-is-identity 200
  (prop/for-all [s gen-source
                 a (gen/choose 1 6)
                 b (gen/choose 1 6)]
    (let [a' (min a b), b' (max a b)]
      (or (not (lines/contains-extent? s a' b'))
          (= s (lines/splice s a' b' (lines/slice s a' b')))))))

(defspec uniquify-always-produces-unique-ids 200
  (prop/for-all [ds (gen/vector gen-decl 0 12)]
    (ids/unique? (ids/uniquify ds))))

(defspec uniquify-preserves-count-and-order 200
  (prop/for-all [ds (gen/vector gen-decl 0 12)]
    (let [out (ids/uniquify ds)]
      (and (= (count ds) (count out))
           (= (map (comp :name ids/parse :id) ds)
              (map (comp :name ids/parse :id) out))))))

(defspec mint-and-parse-are-inverse 200
  (prop/for-all [m (gen/elements ["src.lib" "src.store"])
                 c (gen/elements ["" "Memory" "Memory#Store"])
                 n gen-ident]
    (= {:module m :container c :name n}
       (ids/parse (ids/mint m c n)))))

(defspec resolve-edition-is-total-and-in-range 200
  (prop/for-all [c (gen/elements [nil "" "[package]\nedition = \"2018\"\n"
                                  "[package]\nedition.workspace = true\n"
                                  "junk" "[package]\nedition = \"1999\"\n"])
                 w (gen/elements [nil "" "[workspace.package]\nedition = \"2024\"\n" "junk"])]
    (contains? cargo/editions (cargo/resolve-edition c w))))

(defspec tag->kind-is-total 200
  (prop/for-all [t (gen/one-of [(gen/elements (vec vocab/all-tags))
                                (gen/fmap str gen/string-alphanumeric)])]
    (keyword? (kind/tag->kind t))))

;; =============================================================================
;; The coverage gate
;; =============================================================================

(deftest every-declaration-tag-maps-to-a-kind
  (testing "the universe comes from syn, not from the keys of the kind map"
    (is (seq vocab/declaration-tags)
        "a vacuous universe would make the next assertion pass for any map")
    (is (= 31 (count vocab/declaration-tags))
        "syn 3.0.5 declares 31 declaration-level variants")
    (is (empty? kind/unmapped)
        (str "a syn upgrade introduced variants with no kind: " kind/unmapped))))

(deftest the-vocabulary-is-derived-and-says-where-from
  (testing "provenance is recorded, so a reader can check which syn this is"
    (is (str/includes? (str (:source vocab/derived)) "visit.rs"))
    (is (= 33 (:enums vocab/derived)))
    (is (= 210 (:tags vocab/derived)))))
