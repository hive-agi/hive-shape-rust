(ns hive-shape-rust.splice-validity-test
  "The validity check a raw splice is gated by (`edit/verify` with `:path` and
   `:input`), over the two shapes that used to be refused UNMODIFIED: an
   edition-2024 crate using let-chains, and a module root declaring an
   out-of-line `mod x;`.

   The oracle is substituted through its port (`edit/*formatter*`) wherever
   rustfmt itself is not the subject; one `^:toolchain` test runs the real
   rustfmt over real fixture crates."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-rust.boundary.project :as project]
            [hive-shape-rust.boundary.rustfmt :as rustfmt]
            [hive-shape-rust.edit :as edit]
            [hive-shape-rust.port :as port])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def main-rs
  (str/join "\n"
            ["mod x;"
             ""
             "fn f() -> Option<i32> {"
             "    Some(2)"
             "}"
             ""
             "fn main() {"
             "    if let Some(a) = f()"
             "        && a > 1"
             "    {}"
             "    x::g();"
             "}"
             ""]))

(def x-rs "pub fn g() {}\n")

(defn- temp-dir []
  (.toFile (Files/createTempDirectory "hive-shape-rust-splice" (make-array FileAttribute 0))))

(defn- write! [dir rel text]
  (let [f (io/file dir rel)]
    (io/make-parents f)
    (spit f text)
    f))

(defn- crate!
  "A fixture crate: `cargo-toml` at the root, src/main.rs and src/x.rs.
   -> the absolute path of src/main.rs."
  [dir cargo-toml]
  (write! dir "Cargo.toml" cargo-toml)
  (write! dir "src/x.rs" x-rs)
  (str (write! dir "src/main.rs" main-rs)))

(defn- trivial-splice [s] (str/replace s "Some(2)" "Some(3)"))

(defn- broken-splice [s] (str/replace s "Some(2)" "Some(2"))

;; =============================================================================
;; Through the port: a recording, parse-refusing stub
;; =============================================================================

(defn- recording-oracle
  "An `IFormatter` that refuses any text containing an unbalanced `Some(2`
   as a parse error, answers everything else unchanged, and records the
   facts of every call in `calls`."
  [calls]
  (reify port/IFormatter
    (formatter-available? [_] true)
    (format-source [_ source facts]
      (swap! calls conj facts)
      (if (str/includes? source "Some(2\n")
        {:error :rustfmt/refused :reason "expected one of `)`"}
        {:source source}))))

(def facts-2024 (assoc project/default-facts :edition "2024"))

(deftest a-broken-splice-is-blamed-on-the-splice
  (let [calls (atom [])]
    (binding [edit/*formatter* (recording-oracle calls)
              edit/*facts-source* (project/fixed facts-2024)]
      (let [a (edit/verify (broken-splice main-rs) {:input main-rs})]
        (is (= :rustfmt/refused (:error a)))
        (is (= :parse (:check a)))
        (is (false? (:input-failed? a)) "the original parsed, so the splice broke it")
        (is (str/includes? (:reason a) "edition 2024"))
        (is (str/includes? (:reason a) "the edit introduced it"))
        (is (= 2 (count @calls)) "candidate, then the original to tell them apart")
        (is (every? #(= "2024" (:edition %)) @calls))))))

(deftest a-pre-existing-failure-is-not-blamed-on-the-splice
  (binding [edit/*formatter* (recording-oracle (atom []))
            edit/*facts-source* (project/fixed facts-2024)]
    (let [orig (broken-splice main-rs)
          a (edit/verify (str/replace orig "fn main" "fn main2") {:input orig})]
      (is (= :input-not-parseable (:error a)))
      (is (true? (:input-failed? a)))
      (is (str/includes? (:reason a) "ORIGINAL already failed")))))

(deftest a-format-failure-names-its-check
  (binding [edit/*formatter* (reify port/IFormatter
                               (formatter-available? [_] true)
                               (format-source [_ s _] {:source (str/trim s)}))
            edit/*facts-source* (project/fixed facts-2024)]
    (testing "input clean-by-this-oracle is impossible here, so both fail format"
      (let [a (edit/verify main-rs {:input main-rs})]
        (is (= :input-not-formatted (:error a)))
        (is (= :format (:check a)))
        (is (true? (:input-failed? a)))))
    (testing "no :input, no blame either way"
      (let [a (edit/verify main-rs)]
        (is (= :not-formatted (:error a)))
        (is (not (contains? a :input-failed?)))))))

(deftest a-clean-splice-passes-through-the-port
  (binding [edit/*formatter* (recording-oracle (atom []))
            edit/*facts-source* (project/fixed facts-2024)]
    (is (= (trivial-splice main-rs)
           (edit/verify (trivial-splice main-rs) {:input main-rs})))))

(deftest a-relative-path-still-finds-its-crate
  (let [dir (temp-dir)
        _ (crate! dir "[package]\nname = \"fx\"\nedition = \"2024\"\n")
        cwd (.getAbsoluteFile (io/file "."))
        rel (str (.relativize (.toPath cwd) (.toPath (io/file dir "src" "main.rs"))))]
    (is (= "2024" (:edition (project/facts rel))))))

;; =============================================================================
;; The real rustfmt, over real fixture crates
;; =============================================================================

(deftest ^:toolchain edition-2024-mod-roots-verify-unmodified-and-after-a-splice
  (if-not (rustfmt/available?)
    (is true "rustfmt absent; not measured")
    (doseq [[label cargo-toml]
            [["own edition" "[package]\nname = \"fx\"\nversion = \"0.1.0\"\nedition = \"2024\"\n"]
             ["workspace edition"
              "[workspace]\nmembers = []\n\n[workspace.package]\nedition = \"2024\"\n\n[package]\nname = \"fx\"\nversion = \"0.1.0\"\nedition.workspace = true\n"]]]
      (let [path (crate! (temp-dir) cargo-toml)
            opts {:path path :input main-rs}]
        (testing label
          (is (= "2024" (:edition (project/facts path))))
          (is (= main-rs (edit/verify main-rs {:path path}))
              "the unmodified let-chain module root is valid")
          (is (= (trivial-splice main-rs) (edit/verify (trivial-splice main-rs) opts))
              "a trivial splice of it is valid")
          (let [a (edit/verify (broken-splice main-rs) opts)]
            (is (= :rustfmt/refused (:error a)) "a broken splice is still refused")
            (is (false? (:input-failed? a)))
            (is (= :parse (:check a))))
          (let [a (edit/replace-decl main-rs 3 "fn f() -> Option<i32> {\n    Some(4)\n}" {:path path})]
            (is (str/includes? (:source a) "Some(4)")
                (str "a tier edit on the module root lands: " (pr-str a)))))))))

(deftest ^:toolchain edition-2021-refuses-the-let-chain-as-pre-existing
  (if-not (rustfmt/available?)
    (is true "rustfmt absent; not measured")
    (let [path (crate! (temp-dir) "[package]\nname = \"fx\"\nedition = \"2021\"\n")
          a (edit/verify (trivial-splice main-rs) {:path path :input main-rs})]
      (is (= :input-not-parseable (:error a)))
      (is (true? (:input-failed? a)) "the original already failed, the splice is not blamed"))))
