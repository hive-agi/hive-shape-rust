(ns hive-shape-rust.tck-test
  "Conformance against hive-shape's own TCK, plus the index and refs answers
   measured on the golden crate.

   `:ok` true is NOT the claim. A law that did not run is not a law that
   passed, so `:skips` is asserted empty separately: with a skip the summary
   reads identically while the rung is hollow."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-rust.calc.ids :as ids]
            [hive-shape-rust.descriptor :as d]
            [hive-shape-rust.index :as index]
            [hive-shape-rust.parse :as parse]
            [hive-shape-rust.refs :as refs]
            [hive-shape.lang.tck :as tck]))

(def golden-root "test/golden/rustmod")

(def fixture
  "The TCK fixture. `differs`, LAST so the line-addressed laws keep their
   lines, is the declaration the evidence laws refuse: the kernel has no
   inequality. `:provable-decl` and `:unprovable-decl` are declaration VALUES
   as this tier's own `:parse` answers them, PRESENT only when the syn helper
   answered: an absent key skips the evidence laws, where a nil one would
   fail them for the wrong reason."
  (let [source (str/join "\n"
                         ["use std::fmt;" "" "pub fn add(a: i32, b: i32) -> i32 {" "    a + b" "}"
                          "" "pub fn sub(a: i32, b: i32) -> i32 {" "    a - b" "}"
                          "" "pub fn differs(a: i32, b: i32) -> bool {" "    a != b" "}" ""])
        decls  (when (parse/available?) (:decls (parse/parse source)))
        decl   (fn [n] (first (filter #(= n (:name %)) decls)))]
    (merge {:source source
            :decl-line 3
            :new-text "pub fn add(a: i32, b: i32) -> i32 {\n    b + a\n}"
            :absent-import "definitely::not::there"
            :root golden-root
            :ref-id "src.store/Memory.save"}
           (when-let [d (decl "add")] {:provable-decl d})
           (when-let [d (decl "differs")] {:unprovable-decl d}))))

(defn available? [] (parse/available?))

(deftest the-descriptor-conforms-to-hive-shapes-schema
  (is (d/valid-descriptor? d/descriptor))
  (is (= 17 (count (d/entry-symbols d/descriptor)))
      "every entry point hive-shape publishes is named, the two evidence entries included"))

(deftest ^:toolchain the-tier-conforms-at-all-three-rungs
  (if-not (available?)
    (is true "the syn helper could not be built; conformance was not measured")
    (let [r (tck/conform d/descriptor fixture)]
      (is (empty? (:skips r))
          (str "a skipped law is not a passed law: " (mapv :law (:skips r))))
      (is (= 35 (count (:runs r))) "every published law ran, the six evidence laws included")
      (is (:ok r) (str "failed: " (mapv :law (remove :ok (:runs r)))))
      (testing "each rung reports separately, because they are different evidence"
        (doseq [[rung t] (:rungs r)]
          (is (zero? (:failed t)) (str rung " had failures"))
          (is (zero? (:skipped t)) (str rung " had skips"))
          (is (pos? (:ran t)) (str rung " ran nothing")))))))

;; =============================================================================
;; The golden crate: the counterexample the id scheme exists for
;; =============================================================================

(deftest ^:toolchain a-name-declared-four-times-gets-four-ids
  (if-not (available?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)
          saves (->> (:nodes i) (filter #(= "save" (:name %))) (map :id) set)]
      (is (contains? saves "src.store/Store.save") "the trait's own declaration")
      (is (contains? saves "src.store/Memory.save") "the inherent impl")
      (is (contains? saves "src.store/Memory#Store.save") "the trait impl on the same type")
      (is (contains? saves "src.store/Null.save") "a different type")
      (is (= 4 (count saves))
          "a package.Name id would collapse all four and make three unaddressable"))))

(deftest ^:toolchain every-indexed-id-is-unique
  (if-not (available?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)]
      (is (pos? (count (:nodes i))) "a vacuous index would make the next assertion meaningless")
      (is (ids/unique? (:nodes i))
          "a duplicate id makes refs answer about the wrong declaration while looking right"))))

(deftest ^:toolchain index-paths-are-relative-to-the-root
  (if-not (available?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)]
      (is (every? #(not (str/starts-with? (str (:file %)) "/")) (:nodes i)))
      (is (every? #(not (str/includes? (str (:file %)) golden-root)) (:nodes i))
          "the root must not be repeated inside the path it is the root of"))))

(deftest ^:toolchain the-index-states-its-edge-limit-rather-than-guessing
  (if-not (available?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)
          ids (into #{} (map :id) (:nodes i))]
      (is (= #{:imports} (into #{} (map :rel) (:edges i)))
          "only `mod <name>;` is resolved; a call or a `use` edge would be a guess, which is worse than none")
      (is (every? ids (map :from (:edges i)))
          "every edge leaves from a node this answer reported, so the TCK law is not vacuous")
      (is (= (count (:edges i)) (get-in i [:stats :edges]))
          "stats count what the answer carries"))))

(deftest ^:toolchain artifact-directories-are-not-indexed
  (if-not (available?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)]
      (is (not-any? #(str/includes? (str (:file %)) "target/") (:nodes i))
          "a build directory's generated code is not the crate's declarations"))))

(deftest ^:toolchain refs-resolves-exactly-one-definition
  (if-not (available?)
    (is true "helper unavailable; not measured")
    (let [a (refs/refs golden-root "src.store/Memory.save" nil)
          defs (filter (comp #{:def} :kind) (:sites a))]
      (is (= "save" (:name a)))
      (is (= 1 (count defs))
          "the def site is the first name token INSIDE the extent, not the extent's first line, which is a doc comment")
      (is (pos? (count (:sites a))) "a lexical answer still has to find something"))))

(deftest ^:toolchain refs-is-honest-about-being-lexical
  (if-not (available?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)
          a (refs/refs golden-root "src.store/Memory.save" nil)]
      (is (refs/shared-name? i "src.store/Memory.save")
          "`save` IS declared on more than one container, so a caller renaming from these sites must be told")
      (is (str/includes? (refs/describe-limit a) "lexical")))))

(deftest ^:toolchain a-site-slice-is-exactly-the-name
  (if-not (available?)
    (is true "helper unavailable; not measured")
    (let [a (refs/refs golden-root "src.store/Memory.save" nil)]
      (doseq [s (:sites a)]
        (let [line (nth (str/split (slurp (str golden-root "/" (:file s))) #"\n" -1)
                        (dec (:line s)))]
          (is (= "save" (subs line (dec (:col s)) (dec (:end-col s))))
              (str "site at " (:file s) ":" (:line s) " does not slice to the name")))))))
