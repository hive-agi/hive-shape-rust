;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.boundary.project
  "`IProjectFacts` over the real filesystem: which crate, which edition, which
   rustfmt config governs a given .rs path.

   The only impure part is the walk up the directory tree; every decision it
   feeds is `calc.cargo`. TOTAL: a path outside any crate answers the
   documented defaults."
  (:require [clojure.java.io :as io]
            [hive-shape-rust.calc.cargo :as cargo]
            [hive-shape-rust.port :as port])
  (:import [java.io File]))

(def ^:const config-names
  "The two spellings rustfmt accepts, in the order rustfmt prefers them."
  ["rustfmt.toml" ".rustfmt.toml"])

(defn- ancestors-of
  "`path` and every directory above it, nearest first.

   Absolutized first: a relative `src/main.rs` otherwise runs out of parents
   at `src` and never reaches the Cargo.toml that names the edition."
  [path]
  (let [f (.getAbsoluteFile (io/file path))
        start (if (.isDirectory f) f (.getParentFile f))]
    (take-while some? (iterate #(.getParentFile ^File %) start))))

(defn- first-file
  "The first existing `name` in `dirs`, or nil."
  [dirs names]
  (first (for [d dirs, n names
               :let [f (io/file d n)]
               :when (.isFile f)]
           f)))

(defn find-config
  "The rustfmt.toml governing `path`, as a File, or nil."
  [path]
  (first-file (ancestors-of path) config-names))

(defn find-crate
  "The nearest Cargo.toml above `path`, as a File, or nil."
  [path]
  (first-file (ancestors-of path) ["Cargo.toml"]))

(defn find-workspace
  "The nearest Cargo.toml above `path` that declares `[workspace]`, or nil.

   Searched independently of `find-crate`: a member crate's own Cargo.toml is
   not the workspace root, and the root may be several levels up."
  [path]
  (first (for [d (ancestors-of path)
               :let [f (io/file d "Cargo.toml")]
               :when (and (.isFile f) (cargo/workspace? (slurp f)))]
           f)))

(defn facts
  "The ProjectFacts governing `path`. Never throws."
  [path]
  (let [crate (try (find-crate path) (catch Exception _ nil))
        ws (try (find-workspace path) (catch Exception _ nil))
        cfg (try (find-config path) (catch Exception _ nil))
        read* (fn [^File f] (when f (try (slurp f) (catch Exception _ nil))))]
    {:edition (cargo/resolve-edition (read* crate) (read* ws) (read* cfg))
     :config-path (some-> cfg .getAbsolutePath)
     :crate-root (some-> crate .getParentFile .getAbsolutePath)
     :workspace-root (some-> ws .getParentFile .getAbsolutePath)}))

(defrecord FsProjectFacts []
  port/IProjectFacts
  (facts-for [_ path] (facts path)))

(def source
  "The default facts source. A value, so a caller can substitute another."
  (->FsProjectFacts))

(def default-facts
  "What a path outside any crate gets. Also the substitute a test reaches for
   when it wants the oracle pinned rather than discovered."
  {:edition cargo/default-edition
   :config-path nil
   :crate-root nil
   :workspace-root nil})

(defn fixed
  "An `IProjectFacts` that answers `f` for every path. For tests and for a
   caller that has already resolved the facts once."
  [f]
  (reify port/IProjectFacts
    (facts-for [_ _] f)))
