;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.mod-edges-test
  "The `:imports` edges: golden + property + mutation over the pure
   calculation, and the golden crate end to end.

   The end-to-end case is the one that makes hive-shape's
   `:index/edge-sources-resolve-to-nodes` law measure something: with edges
   present its universe is no longer empty."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-rust.calc.mod-edges :as me]
            [hive-shape-rust.index :as index]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; One reading of the module declarations
;; =============================================================================

(deftest mod-declarations-carry-name-line-and-the-path-attribute
  (let [src "pub mod store;\n\n#[cfg(test)]\nmod tests {\n    mod inner;\n}\n\n#[path = \"elsewhere.rs\"]\nmod odd;\n\npub(crate) mod util;\n"]
    (is (= [{:name "store" :line 1 :path-attr? false}
            {:name "odd" :line 9 :path-attr? true}
            {:name "util" :line 11 :path-attr? false}]
           (me/mod-declarations src))
        "a block mod and a nested mod are not file-scope external declarations;
         a #[path] is seen and marked")))

;; =============================================================================
;; The calculation
;; =============================================================================

(def ^:private nodes
  "A crate shaped like the golden one, plus the two traps the golden crate
   measured: store.rs carries an inline `mod tests` whose members sit at a
   DEEPER module, and lib.rs carries an impl member that shares the name of
   the file-scope `mod store;`."
  [{:id "src.lib/store" :name "store" :module "src.lib" :file "src/lib.rs"}
   {:id "src.lib/describe" :name "describe" :module "src.lib" :file "src/lib.rs"}
   {:id "src.lib/Cfg.store" :name "store" :module "src.lib" :file "src/lib.rs" :parent "Cfg"}
   {:id "src.store/Memory" :name "Memory" :module "src.store" :file "src/store.rs"}
   {:id "src.store/Memory.save" :name "save" :module "src.store" :file "src/store.rs"
    :parent "Memory"}
   {:id "src.store/deep" :name "deep" :module "src.store" :file "src/store.rs"}
   {:id "src.store.tests/round_trips" :name "round_trips" :module "src.store.tests" :file "src/store.rs"}
   {:id "src.store.tests/deep" :name "deep" :module "src.store.tests" :file "src/store.rs"}
   {:id "src.store.deep.mod/x" :name "x" :module "src.store.deep.mod" :file "src/store/deep/mod.rs"}
   {:id "src.store.deep.mod/leaf" :name "leaf" :module "src.store.deep.mod" :file "src/store/deep/mod.rs"}
   {:id "src.store.deep.leaf/y" :name "y" :module "src.store.deep.leaf" :file "src/store/deep/leaf.rs"}])

(deftrifecta module-dir-trifecta hive-shape-rust.calc.mod-edges/module-dir
  {:golden-path "test/golden/edn/mod-edges-module-dir.edn"
   :cases {:lib "src/lib.rs"
           :main "src/main.rs"
           :mod-rs "src/store/mod.rs"
           :plain "src/store.rs"
           :nested-plain "src/a/b.rs"
           :root-plain "top.rs"
           :root-main "main.rs"}
   :gen (gen/elements ["src/lib.rs" "src/main.rs" "src/x/mod.rs" "src/x.rs" "a/b/c.rs" "c.rs"])
   :num-tests 100
   :mutations [["always-the-dir" (fn [f] (or (some-> (re-find #"^(.*)/[^/]*$" f) second) ""))]
               ["never-the-dir" (fn [f] (str/replace f #"\.rs$" ""))]]})

(deftrifecta resolve-mod-trifecta hive-shape-rust.calc.mod-edges/resolve-mod
  {:golden-path "test/golden/edn/mod-edges-resolve-mod.edn"
   :apply? true
   :cases {:sibling-file ["src/lib.rs" "store" #{"src/store.rs"}]
           :mod-rs ["src/lib.rs" "store" #{"src/store/mod.rs"}]
           :under-stem ["src/store.rs" "deep" #{"src/store/deep/mod.rs"}]
           :under-mod-rs ["src/store/deep/mod.rs" "leaf" #{"src/store/deep/leaf.rs"}]
           :absent ["src/lib.rs" "gone" #{"src/store.rs"}]
           :ambiguous ["src/lib.rs" "store" #{"src/store.rs" "src/store/mod.rs"}]}
   :gen (gen/tuple (gen/elements ["src/lib.rs" "src/store.rs" "src/store/deep/mod.rs"])
                   (gen/elements ["store" "deep" "leaf" "gone"])
                   (gen/set (gen/elements ["src/store.rs" "src/store/mod.rs" "src/store/deep/mod.rs"
                                           "src/store/deep/leaf.rs" "src/deep.rs"])
                            {:max-elements 4}))
   :num-tests 100
   :mutations [["always-nil" (fn [_ _ _] nil)]
               ["first-hit-even-when-ambiguous"
                (fn [file name files]
                  (let [d (me/module-dir file) p (if (str/blank? d) "" (str d "/"))]
                    (first (filter (set files) [(str p name ".rs") (str p name "/mod.rs")]))))]
               ["ignores-the-mod-rs-rule"
                (fn [file name files]
                  (let [d (or (some-> (re-find #"^(.*)/[^/]*$" file) second) "")
                        p (if (str/blank? d) "" (str d "/"))
                        hits (filter (set files) [(str p name ".rs") (str p name "/mod.rs")])]
                    (when (= 1 (count hits)) (first hits))))]]})

(deftrifecta edges-trifecta hive-shape-rust.calc.mod-edges/edges
  {:golden-path "test/golden/edn/mod-edges-edges.edn"
   :apply? true
   :cases {:root-to-file [{:nodes nodes} {"src/lib.rs" [{:name "store" :line 4 :path-attr? false}]}]
           :file-to-mod-rs [{:nodes nodes} {"src/store.rs" [{:name "deep" :line 2 :path-attr? false}]}]
           :mod-rs-to-sibling [{:nodes nodes} {"src/store/deep/mod.rs" [{:name "leaf" :line 1 :path-attr? false}]}]
           :path-attr-dropped [{:nodes nodes} {"src/lib.rs" [{:name "store" :line 4 :path-attr? true}]}]
           :unindexed-target [{:nodes nodes} {"src/lib.rs" [{:name "gone" :line 1 :path-attr? false}]}]
           :declaration-not-a-node [{:nodes nodes} {"src/lib.rs" [{:name "ghost" :line 1 :path-attr? false}]}]
           :nothing [{:nodes nodes} {}]}
   :gen (gen/tuple (gen/return {:nodes nodes})
                   (gen/map (gen/elements ["src/lib.rs" "src/store.rs" "src/store/deep/mod.rs"])
                            (gen/vector (gen/hash-map :name (gen/elements ["store" "deep" "leaf" "ghost"])
                                                      :line gen/s-pos-int
                                                      :path-attr? gen/boolean)
                                        0 3)
                            {:max-elements 3}))
   :num-tests 100
   :mutations [["always-empty" (fn [_ _] [])]
               ["follows-path-attrs"
                (fn [a dbf] (me/edges a (into {} (map (fn [[f ds]] [f (map #(assoc % :path-attr? false) ds)])) dbf)))]
               ["last-nodes-module-is-the-files"
                ;; The defect the golden crate measured: store.rs's inline
                ;; `mod tests` sorts last, so :to came out src.store.tests.
                (fn [{:keys [nodes]} dbf]
                  (let [mf (into {} (map (juxt :file :module)) nodes) files (set (keys mf))
                        dn (into {} (comp (remove :parent) (map (fn [n] [[(:file n) (:name n)] (:id n)]))) nodes)]
                    (into [] (for [[f ds] (sort-by key dbf), {:keys [name line path-attr?]} ds
                                   :when (not path-attr?)
                                   :let [to (mf (me/resolve-mod f name files)) from (dn [f name])]
                                   :when (and to from)]
                               {:from from :to to :rel :imports :line line}))))]
               ["from-is-the-module"
                (fn [{:keys [nodes]} dbf]
                  (let [mf (me/file-module nodes) files (set (keys mf))]
                    (into [] (for [[f ds] dbf, {:keys [name line path-attr?]} ds
                                   :when (not path-attr?)
                                   :let [to (mf (me/resolve-mod f name files))] :when (and to (mf f))]
                               {:from (mf f) :to to :rel :imports :line line}))))]]})

(defspec every-edge-leaves-from-a-reported-node-and-lands-on-a-reported-module 200
  (prop/for-all [dbf (gen/map (gen/elements ["src/lib.rs" "src/store.rs" "src/store/deep/mod.rs" "src/main.rs"])
                              (gen/vector (gen/hash-map :name (gen/elements ["store" "deep" "leaf" "ghost" "lib"])
                                                        :line gen/s-pos-int
                                                        :path-attr? gen/boolean)
                                          0 3)
                              {:max-elements 3})]
    (let [ids (into #{} (map :id) nodes)
          modules (into #{} (map :module) nodes)]
      (every? (fn [{:keys [from to rel]}]
                (and (ids from) (modules to) (= :imports rel)))
              (me/edges {:nodes nodes} dbf)))))

;; =============================================================================
;; The golden crate, end to end
;; =============================================================================

(deftest the-golden-crate-declares-store-from-lib
  (let [root "test/golden/rustmod"]
    (if-not (and (.isDirectory (java.io.File. root))
                 (:available? (index/index-module root {:probe? true})))
      (is true "no toolchain or no golden crate here; nothing to measure")
      (let [a (index/index-module root {})
            ids (into #{} (map :id) (:nodes a))]
        (testing "lib.rs's `pub mod store;` is one edge; `use` lines are none"
          (is (= [{:from "src.lib/store" :to "src.store" :rel :imports :line 4}]
                 (:edges a))))
        (testing "the edge leaves from a node the same answer reported, which is what the TCK law checks"
          (is (every? ids (map :from (:edges a)))))
        (testing "stats count what the answer carries"
          (is (= (count (:edges a)) (get-in a [:stats :edges]))))))))
