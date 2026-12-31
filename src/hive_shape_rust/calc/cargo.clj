;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.calc.cargo
  "Cargo.toml TEXT -> the facts the oracle needs. Pure: text in, data out.
   Finding WHICH Cargo.toml governs a path is `boundary.project`.

   NOT a TOML parser. It reads `edition` out of `[package]` and
   `[workspace.package]` and understands nothing else; an unrecognised shape
   yields nil so the caller falls back to a documented default.

   Why edition matters: an earlier design decision."
  (:require [clojure.string :as str]))

(def ^:const default-edition
  "What a path outside any crate gets. NOT cargo's own default, which is 2015
   and would refuse `async`."
  "2021")

(def ^:const editions
  "The editions rustfmt accepts. Named so an unknown value is caught here
   rather than passed through to the command line."
  #{"2015" "2018" "2021" "2024"})

(defn- strip-comment
  "A TOML line with its `#` comment removed, ignoring `#` inside a string."
  [line]
  (let [n (count line)]
    (loop [i 0 in-str? false]
      (cond
        (>= i n) line
        (= \" (nth line i)) (recur (inc i) (not in-str?))
        (and (= \# (nth line i)) (not in-str?)) (subs line 0 i)
        :else (recur (inc i) in-str?)))))

(defn sections
  "`toml` -> `{section-name [line ...]}`, the top-level table split.

   Lines before any `[table]` header land under `\"\"`, which is where a
   Cargo.toml never puts anything but where a fragment might."
  [toml]
  (->> (str/split-lines (str toml))
       (map strip-comment)
       (reduce (fn [{:keys [current acc]} line]
                 (if-let [[_ name*] (re-matches #"\s*\[([^\]]+)\]\s*" line)]
                   {:current name* :acc (update acc name* #(or % []))}
                   {:current current :acc (update acc current (fnil conj []) line)}))
               {:current "" :acc {}})
       :acc))

(defn- key-in
  "The raw value text of `k` within `lines`, or nil."
  [lines k]
  (some (fn [line]
          (when-let [[_ v] (re-matches (re-pattern (str "\\s*" k "\\s*=\\s*(.+?)\\s*")) line)]
            v))
        lines))

(defn- unquote-str
  "`\"2024\"` -> `2024`. nil stays nil."
  [v]
  (when v
    (let [t (str/trim v)]
      (if (and (>= (count t) 2) (str/starts-with? t "\"") (str/ends-with? t "\""))
        (subs t 1 (dec (count t)))
        t))))

(defn package-edition
  "The edition `[package]` declares, as one of:

     a string      the crate names it outright
     :workspace    the crate defers up (`edition.workspace = true`)
     nil           the crate says nothing, or something unrecognised

   `:workspace` is NOT collapsed into nil: it is an instruction to look one
   level up, and collapsing it formats a 2024 crate as 2021."
  [toml]
  (let [pkg (get (sections toml) "package")]
    (when pkg
      (let [raw (key-in pkg "edition")
            v (unquote-str raw)]
        (cond
          (nil? raw) nil
          (contains? editions v) v
          ;; `edition.workspace = true` and `edition = { workspace = true }`
          ;; are the two spellings cargo accepts for the same thing.
          (and raw (str/includes? raw "workspace")) :workspace
          (and raw (str/includes? (str/join " " pkg) "edition.workspace")) :workspace
          :else nil)))))

(defn workspace-edition
  "The edition `[workspace.package]` declares, or nil.

   This is what a member crate's `:workspace` resolves against."
  [toml]
  (let [wp (get (sections toml) "workspace.package")]
    (when wp
      (let [v (unquote-str (key-in wp "edition"))]
        (when (contains? editions v) v)))))

(defn workspace?
  "True when `toml` declares a `[workspace]` table, i.e. it is a root."
  [toml]
  (contains? (sections toml) "workspace"))

(defn config-edition
  "The `edition` a rustfmt.toml declares at top level, or nil."
  [toml]
  (let [v (unquote-str (key-in (get (sections toml) "") "edition"))]
    (when (contains? editions v) v)))

(defn resolve-edition
  "The edition to use, given the crate's own toml, its workspace root's, and
   optionally the governing rustfmt.toml. Total: there is always an answer.

   Precedence: the crate's own edition, then the workspace's, then the
   rustfmt.toml's `edition`, then `default-edition`. Cargo wins over
   rustfmt.toml because `cargo fmt` passes the package edition on the command
   line, which overrides the config file.

   TWO DELIBERATE DEVIATIONS FROM CARGO, both toward a usable oracle:

   1. A crate naming no edition inherits the WORKSPACE's, where cargo would
      say 2015. A silent member of a 2024 workspace is far more likely to be
      2024 source than 2015 source.
   2. With nothing declared anywhere the answer is `default-edition` (2021),
      not 2015.

   Both err toward accepting source rather than refusing it, because a
   refusal from a too-old edition reads as the SOURCE being broken."
  ([crate-toml workspace-toml]
   (resolve-edition crate-toml workspace-toml nil))
  ([crate-toml workspace-toml config-toml]
   (let [own (package-edition crate-toml)]
     (or (when (string? own) own)
         (workspace-edition workspace-toml)
         (config-edition config-toml)
         default-edition))))
