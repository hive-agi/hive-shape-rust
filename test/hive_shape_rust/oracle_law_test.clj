(ns hive-shape-rust.oracle-law-test
  "The render law, and the fact that it is CONFIG-RELATIVE.

   Two kinds of test here, and they are kept apart on purpose. The ones using
   `identity-oracle` / `fixed` facts exercise the TIER and need no toolchain.
   The ones marked `^:toolchain` shell out to the real rustfmt and are skipped
   when it is absent, because a missing rustfmt is not a failing tier."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-rust.boundary.project :as project]
            [hive-shape-rust.boundary.rustfmt :as rustfmt]
            [hive-shape-rust.calc.cargo :as cargo]
            [hive-shape-rust.edit :as edit]
            [hive-shape-rust.imports :as imports]
            [hive-shape-rust.policy.oracle :as oracle]
            [hive-shape-rust.port]
            [hive-shape-rust.render :as render]))

(def clean-source
  (str/join "\n"
            ["use std::fmt;" "" "pub fn add(a: i32, b: i32) -> i32 {" "    a + b" "}"
             "" "pub fn sub(a: i32, b: i32) -> i32 {" "    a - b" "}" ""]))

(def dirty-source "pub fn add(a:i32,b:i32)->i32{a+b}\n")

(defn toolchain? [] (rustfmt/available?))

;; =============================================================================
;; The tier, with the oracle substituted
;; =============================================================================

(deftest verify-answers-the-source-when-the-oracle-changes-nothing
  (binding [edit/*formatter* (rustfmt/identity-oracle)
            edit/*facts-source* (project/fixed project/default-facts)]
    (is (= clean-source (edit/verify clean-source))
        "an oracle that changes nothing makes every source clean")))

(deftest an-edit-refuses-when-the-input-was-already-dirty
  (binding [edit/*formatter* (reify hive-shape-rust.port/IFormatter
                               (formatter-available? [_] true)
                               (format-source [_ s _] {:source (str s "\n")}))
            edit/*facts-source* (project/fixed project/default-facts)]
    (let [a (edit/delete-decl clean-source 3)]
      (is (= :input-not-formatted (:error a))
          "the input is checked FIRST, so a caller learns which side was unclean")
      (is (some? (:oracle a))
          "a refusal names the oracle it measured under"))))

(deftest a-refusal-always-names-its-oracle
  (binding [edit/*formatter* (reify hive-shape-rust.port/IFormatter
                               (formatter-available? [_] true)
                               (format-source [_ _ _] {:source "something else"}))
            edit/*facts-source* (project/fixed {:edition "2024"
                                                :config-path "/somewhere/rustfmt.toml"
                                                :crate-root nil
                                                :workspace-root nil})]
    (let [a (edit/verify clean-source)]
      (is (= :not-formatted (:error a)))
      (is (= "2024" (get-in a [:oracle :edition])))
      (is (= "/somewhere/rustfmt.toml" (get-in a [:oracle :config-path]))
          "without this the reader cannot tell dirty source from a misconfigured tier"))))

(deftest the-formatter-is-never-consulted-for-a-render
  (testing "render is pure: it answers with no oracle bound at all"
    (is (= "pub fn f() {}"
           (render/render {:kind :rust/fn :src "pub fn f() {}"})))
    (is (= clean-source (render/render-file {:kind :rust/file :src clean-source})))))

;; =============================================================================
;; The real oracle
;; =============================================================================

(deftest ^:toolchain the-render-law-holds
  (if-not (toolchain?)
    (is true "rustfmt absent; the law was not measured")
    (let [facts project/default-facts
          r (oracle/law-holds? rustfmt/oracle dirty-source facts)]
      (is (:ok r) "(fmt (fmt s)) = (fmt s)")
      (is (= facts (:oracle r))))))

(deftest ^:toolchain a-clean-file-round-trips-through-verify
  (if-not (toolchain?)
    (is true "rustfmt absent; not measured")
    (is (= clean-source (edit/verify clean-source)))))

(deftest ^:toolchain the-oracle-is-config-relative
  (if-not (toolchain?)
    (is true "rustfmt absent; not measured")
    (let [wide "pub fn hello(alpha: u32, beta: u32, gamma: u32, delta: u32) -> u32 {\n    alpha + beta + gamma + delta\n}\n"
          dir (java.nio.file.Files/createTempDirectory
               "hive-shape-rust-cfg" (make-array java.nio.file.attribute.FileAttribute 0))
          cfg (.resolve dir "rustfmt.toml")]
      (spit (.toFile cfg) "max_width = 40\n")
      (let [plain (:source (rustfmt/format-source wide project/default-facts))
            narrow (:source (rustfmt/format-source
                             wide (assoc project/default-facts
                                         :config-path (str cfg))))]
        (is (not= plain narrow)
            "the same bytes format differently under a different rustfmt.toml, which is why verify carries its oracle")
        (is (str/includes? narrow "alpha: u32,\n"))))))

(deftest ^:toolchain edits-land-and-still-verify
  (if-not (toolchain?)
    (is true "rustfmt absent; not measured")
    (testing "every edit re-asserts the postcondition"
      (let [rep (edit/replace-decl clean-source 3
                                  "pub fn add(a: i32, b: i32) -> i32 {\n    b + a\n}")
            del (edit/delete-decl clean-source 3)
            ins (edit/insert-decl-after clean-source 3 "pub fn mul(a: i32, b: i32) -> i32 {\n    a * b\n}")]
        (is (str/includes? (:source rep) "b + a"))
        (is (not (str/includes? (:source del) "pub fn add")))
        (is (str/includes? (:source ins) "a * b"))
        (doseq [[label a] [["replace" rep] ["delete" del] ["insert" ins]]]
          (is (nil? (:error a)) (str label " produced source the oracle refuses"))
          (is (= (:source a) (edit/verify (:source a)))
              (str label " did not leave the file clean")))))))

;; =============================================================================
;; Imports follow the oracle's own convention
;; =============================================================================

(deftest ^:toolchain an-added-use-lands-sorted-and-still-verifies
  (if-not (toolchain?)
    (is true "rustfmt absent; not measured")
    (let [src "use std::fmt;\nuse std::io;\n\npub fn f() {}\n"
          a (imports/edit-imports src {:add ["std::collections::HashMap"]})]
      (is (nil? (:error a)))
      (is (str/includes? (:ok a) "use std::collections::HashMap;"))
      (is (= (:ok a) (edit/verify (:ok a)))
          "rustfmt sorts a contiguous use run, so an appended use would be reformatted")
      (is (< (str/index-of (:ok a) "HashMap") (str/index-of (:ok a) "use std::fmt"))
          "sorted position, not appended"))))

(deftest an-empty-import-edit-is-the-identity
  (let [src "use std::fmt;\n\npub fn f() {}\n"]
    (is (= src (:ok (imports/edit-imports src {})))
        "{} must not rewrite the source")))

(deftest import-ops-are-refused-by-hive-shapes-schema
  (let [a (imports/edit-imports "" {:nonsense true})]
    (is (= :imports/not-import-ops (:error a)))))

(deftest removing-an-absent-import-is-not-an-error
  (let [src "use std::fmt;\n"]
    (is (= src (:ok (imports/edit-imports src {:remove ["not::there"]}))))))

;; =============================================================================
;; Project facts against the real tree
;; =============================================================================

(deftest facts-are-resolved-from-the-crate-the-path-lives-in
  (let [f (project/facts "test/golden/rustmod/src/store.rs")]
    (is (= "2021" (:edition f)) "the golden crate names 2021 outright")
    (is (str/ends-with? (str (:crate-root f)) "test/golden/rustmod"))
    (is (nil? (:config-path f)) "the golden crate carries no rustfmt.toml")))

(deftest facts-for-a-path-outside-any-crate-are-total
  (let [f (project/facts "/nonexistent/scratch.rs")]
    (is (= cargo/default-edition (:edition f)))
    (is (nil? (:crate-root f)))))

(deftest edition-resolution-precedence
  (let [crate-2024 "[package]\nname = \"a\"\nedition = \"2024\"\n"
        crate-ws "[package]\nname = \"a\"\nedition.workspace = true\n"
        crate-silent "[package]\nname = \"a\"\n"
        ws-2024 "[workspace]\nmembers = [\"a\"]\n\n[workspace.package]\nedition = \"2024\"\n"
        cfg-2018 "max_width = 100\nedition = \"2018\"\n"]
    (is (= "2024" (cargo/resolve-edition crate-2024 nil)))
    (is (= "2024" (cargo/resolve-edition crate-ws ws-2024))
        "edition.workspace = true reads [workspace.package]")
    (is (= "2024" (cargo/resolve-edition crate-2024 nil cfg-2018))
        "the crate's edition wins over rustfmt.toml, as with cargo fmt")
    (is (= "2018" (cargo/resolve-edition crate-silent nil cfg-2018))
        "rustfmt.toml's edition applies when cargo declares none")
    (is (= "2018" (cargo/config-edition cfg-2018)))
    (is (nil? (cargo/config-edition "[section]\nedition = \"2024\"\n"))
        "only a top-level key counts")
    (is (= cargo/default-edition (cargo/resolve-edition nil nil nil)))))

(defn- temp-crate!
  "A throwaway crate on disk: `files` maps relative path -> text."
  [files]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "hive-shape-rust-crate" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [[rel text] files]
      (let [f (java.io.File. dir ^String rel)]
        (.mkdirs (.getParentFile f))
        (spit f text)))
    dir))

(def edition-2024-source
  (str "use serde_json::{Value, json};\n"
       "\n"
       "pub mod child;\n"
       "\n"
       "pub fn both(a: Option<u8>, b: Option<u8>) -> Option<(u8, u8)> {\n"
       "    if let Some(x) = a\n"
       "        && let Some(y) = b\n"
       "    {\n"
       "        return Some((x, y));\n"
       "    }\n"
       "    let _ = (Value::Null, json!(1));\n"
       "    None\n"
       "}\n"))

(deftest ^:toolchain an-edition-2024-file-verifies-in-its-crate
  (if-not (toolchain?)
    (is true "rustfmt absent; not measured")
    (let [dir (temp-crate! {"Cargo.toml" "[package]\nname = \"t\"\nversion = \"0.1.0\"\nedition = \"2024\"\n"
                            "src/lib.rs" edition-2024-source})
          path (str (java.io.File. dir "src/lib.rs"))]
      (is (= "2024" (:edition (project/facts path))))
      (is (= edition-2024-source (edit/verify edition-2024-source {:path path}))
          "let-chains, 2024 import order and an out-of-line mod all verify")
      (is (some? (:error (edit/verify edition-2024-source)))
          "outside the crate the same text is measured at the 2021 default and refused"))))

(deftest ^:toolchain a-workspace-member-inherits-the-workspace-edition
  (if-not (toolchain?)
    (is true "rustfmt absent; not measured")
    (let [dir (temp-crate! {"Cargo.toml" "[workspace]\nmembers = [\"m\"]\n\n[workspace.package]\nedition = \"2024\"\n"
                            "m/Cargo.toml" "[package]\nname = \"m\"\nversion = \"0.1.0\"\nedition.workspace = true\n"
                            "m/src/lib.rs" edition-2024-source})
          path (str (java.io.File. dir "m/src/lib.rs"))]
      (is (= "2024" (:edition (project/facts path))))
      (is (= edition-2024-source (edit/verify edition-2024-source {:path path}))))))
