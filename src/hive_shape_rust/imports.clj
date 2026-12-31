;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.imports
  "The file's `use` declarations.

   MEASURED, and the opposite of the Zig tier: rustfmt sorts a CONTIGUOUS run
   of `use` lines alphabetically (`reorder_imports` defaults on), and leaves a
   `use` separated from that run where it is. So a path is inserted into
   SORTED position within the leading run. Appending after the last one, which
   is right for Zig, would produce source rustfmt reformats, and the tier's own
   `verify` would then refuse the tier's own edit.

   `:remove` runs before `:add`. Neither a missing removal nor a duplicate
   addition is an error."
  (:require [clojure.string :as str]
            [hive-shape.lang.schema :as ls]))

(def use-line
  "A file-scope `use <path>;`, optionally `pub`, captured.

   Anchored at column zero: a `use` inside a `mod` block is that module's
   business, not the file's header."
  #"(?m)^(?:pub\s+)?use\s+([^;]+);\s*$")

(defn imported
  "Every path `source` declares at file scope, in source order."
  [source]
  (mapv (comp str/trim second) (map vec (re-seq use-line (str source)))))

(defn- use-line?
  "True when `line` is a file-scope use declaration."
  [line]
  (boolean (re-matches #"^(?:pub\s+)?use\s+[^;]+;\s*$" line)))

(defn- drop-paths
  "Remove the file-scope use declarations naming any path in `paths`."
  [source paths]
  (let [gone (set (map str/trim paths))]
    (if (empty? gone)
      source
      (->> (str/split (str source) #"\n" -1)
           (remove (fn [line]
                     (when-let [[_ p] (re-matches #"^(?:pub\s+)?use\s+([^;]+);\s*$" line)]
                       (contains? gone (str/trim p)))))
           (str/join "\n")))))

(defn- leading-run
  "The `[start end)` index range of the first contiguous run of use lines in
   `ls`, or nil when there is none."
  [ls]
  (when-let [start (first (keep-indexed (fn [i l] (when (use-line? l) i)) ls))]
    [start (loop [i start] (if (and (< i (count ls)) (use-line? (nth ls i)))
                             (recur (inc i))
                             i))]))

(defn- add-paths
  "Introduce `use` declarations for paths not already declared, keeping the
   leading run sorted the way rustfmt would leave it."
  [source paths]
  (let [have (set (imported source))
        wanted (remove have (distinct (map str/trim paths)))]
    (if (empty? wanted)
      source
      (let [ls* (vec (str/split (str source) #"\n" -1))
            new-lines (map #(format "use %s;" %) wanted)]
        (if-let [[start end] (leading-run ls*)]
          (str/join "\n" (concat (subvec ls* 0 start)
                                 (sort (concat (subvec ls* start end) new-lines))
                                 (subvec ls* end)))
          (str/join "\n" (concat (sort new-lines) [""] ls*)))))))

(defn edit-imports
  "Apply `ops` to `source`'s `use` declarations.

   `ops` is an ImportOps: `:remove` before `:add`, both optional, `{}` the
   identity. Anything else is REFUSED by name, and the schema doing the
   refusing is hive-shape's so this tier cannot drift from the registry.

   Answers `{:ok source}`. An edit entry answers `{:source ...}` and this one
   answers `{:ok ...}`; both spellings are hive-shape's, and harmonising them
   would fail the laws that read them."
  [source ops]
  (if-not (ls/valid-import-ops? ops)
    {:error :imports/not-import-ops
     :reason (str "not an ImportOps: " (pr-str ops))}
    {:ok (-> source
             (drop-paths (:remove ops))
             (add-paths (:add ops)))}))
