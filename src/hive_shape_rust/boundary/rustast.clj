;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.boundary.rustast
  "The `syn` host: an `IAstSource` backed by a compiled Rust helper.

   The helper's sources ship in this library's resources and are compiled on
   first use into `~/.cache/hive-shape-rust`, keyed by those sources AND the
   cargo/rustc that build them (`hive-shape.lang.toolchain/helper-key`), so
   editing the helper or upgrading the toolchain invalidates the cache with
   nothing to bump.

   EVERY entry answers a VALUE. A missing toolchain, a failed compile, a
   helper killed by a signal and unreadable output are all `{:error ...}`
   maps. Never a throw, and never a silent empty answer."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-rust.port :as port]
            [hive-shape.lang.toolchain :as toolchain])
  (:import [java.nio.file Files Path Paths]
           [java.nio.file.attribute FileAttribute]))

(def ^:const helper-resources
  "The helper's sources, relative to the classpath root. Order is significant:
   the digest is taken over the concatenation."
  ["rustast/Cargo.toml" "rustast/src/main.rs"])

(defn- helper-key
  "The cache key: the helper's sources AND the toolchain that builds them, so
   a cargo or rustc upgrade rebuilds the helper instead of running the old
   binary against a std it was not compiled for."
  [srcs]
  (toolchain/helper-key (map srcs helper-resources)
                        (str (toolchain/version-of "cargo" "--version") " "
                             (toolchain/version-of "rustc" "--version"))))

(defn- cache-dir ^Path []
  (Paths/get (System/getProperty "user.home")
             (into-array String [".cache" "hive-shape-rust"])))

(defn helper-sources
  "The helper's sources as `{resource-path content}`, or nil if any is absent."
  []
  (let [pairs (map (fn [r] [r (some-> (io/resource r) slurp)]) helper-resources)]
    (when (every? (comp some? second) pairs)
      (into {} pairs))))

(defn- cargo-present? []
  (try (zero? (:exit (sh/sh "cargo" "--version")))
       (catch java.io.IOException _ false)))

(defn- compile-helper
  "Build `srcs` into the cache and answer the binary's path, or `{:error ...}`."
  [srcs key]
  (let [dir (.resolve (cache-dir) ^String key)
        exe (.resolve dir "target/release/rustast")]
    (if (Files/isExecutable exe)
      (str exe)
      (try
        (Files/createDirectories (.resolve dir "src") (make-array FileAttribute 0))
        (spit (.toFile (.resolve dir "Cargo.toml")) (get srcs "rustast/Cargo.toml"))
        (spit (.toFile (.resolve dir "src/main.rs")) (get srcs "rustast/src/main.rs"))
        (let [{:keys [exit err]} (sh/sh "cargo" "build" "--release" :dir (.toFile dir))]
          (if (and (zero? exit) (Files/isExecutable exe))
            (str exe)
            {:error :rustast/compile-failed
             :reason (str/trim (or err "cargo build --release failed"))}))
        (catch Exception e
          {:error :rustast/compile-failed :reason (ex-message e)})))))

(defn helper
  "The compiled helper's path, or an `{:error ...}` map."
  []
  (if-not (cargo-present?)
    {:error :rustast/no-toolchain
     :reason "cargo is not on PATH, so the Rust AST cannot be read"}
    (if-let [srcs (helper-sources)]
      (compile-helper srcs (helper-key srcs))
      {:error :rustast/no-helper-source
       :reason (str "helper resources are missing from the jar: "
                    (str/join ", " helper-resources))})))

(def ^:private cached-helper
  "Memoised so the compile happens once per process and a failure is not
   retried in a loop."
  (memoize helper))

(defn- run
  "Run the helper with `args` and read its answer as EDN. Total."
  [args]
  (let [h (cached-helper)]
    (if (map? h)
      h
      (try
        (let [{:keys [exit out err]} (apply sh/sh h args)]
          (cond
            (and (not (zero? exit)) (str/blank? out))
            {:error :rustast/helper-failed
             :reason (str "exit " exit ": " (str/trim (or err "")))}

            (str/blank? out)
            {:error :rustast/empty-answer
             :reason "the helper exited without writing an answer"}

            :else
            (try (edn/read-string out)
                 (catch Exception e
                   {:error :rustast/unreadable-answer :reason (ex-message e)}))))
        (catch Exception e
          {:error :rustast/helper-failed :reason (ex-message e)})))))

(defn- with-temp-file
  "Write `source` to a temporary .rs file and call `f` with its path."
  [source f]
  (let [dir (Files/createTempDirectory "hive-shape-rust" (make-array FileAttribute 0))
        file (.resolve dir "snippet.rs")]
    (try
      (spit (.toFile file) source)
      (f (str file))
      (finally
        (try (Files/deleteIfExists file) (Files/deleteIfExists dir)
             (catch Exception _ nil))))))

(defrecord SynHost []
  port/IAstSource
  (available? [_]
    (let [a (run ["-probe"])]
      (boolean (and (map? a) (:available? a)))))
  (ast-of [_ source]
    (with-temp-file source (fn [path] (run ["parse" path]))))
  (index-of [_ root]
    (run ["index" (str root)]))
  (sites-of [_ root id]
    (run ["refs" (str root) (str id)])))

(def host
  "The default host. A value, so a caller can substitute another."
  (->SynHost))

(defn vocab-of
  "Re-derive the node vocabulary from syn's own generated visitor.

   A dev operation: the committed `node-tags.edn` is what the tier reads."
  ([] (run ["-vocab"]))
  ([visit-rs] (run ["-vocab" (str visit-rs)])))
