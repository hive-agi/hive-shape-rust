;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.calc.mod-edges
  "A crate's `:imports` edges from its `mod <name>;` declarations, computed
   over data. Pure.

   Only an EXTERNAL module declaration is an edge, because the file it names
   is fixed by a rule the compiler owns and no inference: `<name>.rs` or
   `<name>/mod.rs` under the declaring file's own directory when that file is
   a crate root or a `mod.rs`, and under `<dir>/<stem>/` for any other file.
   A `#[path]` attribute overrides that rule and is NOT followed: the edge is
   dropped rather than guessed. Neither candidate present, or both, is also
   no edge (rustc refuses the second case itself). `use` paths go through
   re-exports and are not edges either.

   `:from` is the declaration's own node, which the TCK's edge-sources law
   resolves; `:to` is the target file's module, the namespace half of every
   id declared there."
  (:require [clojure.string :as str]))

(def ^:private mod-line
  "A file-scope `mod <name>;`, optionally `pub`, with any attribute lines
   directly above it captured so a `#[path]` can be seen. Anchored at column
   zero: a `mod` inside a block is that module's business."
  #"(?m)^((?:#\[[^\n]*\]\s*\n)*)(?:pub(?:\([^)]*\))?\s+)?mod\s+([A-Za-z_][A-Za-z0-9_]*)\s*;")

(defn mod-declarations
  "Every file-scope `mod <name>;` in `source`, in order, as
   `{:name :line :path-attr?}`. `:line` is the 1-based line of the `mod`
   keyword itself, attributes above it not counted."
  [source]
  (let [s (str source)
        m (re-matcher mod-line s)]
    (loop [acc []]
      (if (.find m)
        (let [attrs (or (.group m 1) "")
              at (+ (.start m) (count attrs))]
          (recur (conj acc {:name (.group m 2)
                            :line (inc (count (filter #{\newline} (subs s 0 at))))
                            :path-attr? (boolean (re-find #"#\[\s*path\b" attrs))})))
        acc))))

(defn module-dir
  "The directory a `mod <name>;` in `file` resolves under: the file's own
   directory for a crate root (`lib.rs`, `main.rs`) or a `mod.rs`, and
   `<dir>/<stem>` for any other file."
  [file]
  (let [f (str file)
        dir (or (some-> (re-find #"^(.*)/[^/]*$" f) second) "")
        base (if (str/blank? dir) f (subs f (inc (count dir))))
        stem (str/replace base #"\.rs$" "")]
    (cond
      (#{"lib.rs" "main.rs" "mod.rs"} base) dir
      (str/blank? dir) stem
      :else (str dir "/" stem))))

(defn resolve-mod
  "The root-relative file that `mod <name>;` in `file` names, among the
   indexed `files`; nil when neither candidate is present, or both."
  [file name files]
  (let [d (module-dir file)
        prefix (if (str/blank? d) "" (str d "/"))
        hits (filter (set files) [(str prefix name ".rs") (str prefix name "/mod.rs")])]
    (when (= 1 (count hits)) (first hits))))

(defn file-module
  "Root-relative file -> the module of the file itself, off the `nodes`
   declared in it.

   A file's nodes do not all share one module: an inline `mod tests { .. }`
   gives its members a DEEPER module path. The file's own is the shortest,
   because an inline module always extends it. Taking any node's module,
   or the last one's, answers the inline module whenever it sorts last, which
   is what the golden crate measured."
  [nodes]
  (reduce (fn [m {:keys [file module]}]
            (update m file (fn [cur] (if (or (nil? cur) (< (count module) (count cur))) module cur))))
          {}
          nodes))

(defn edges
  "IndexEdges for `decls-by-file` (root-relative file -> that file's
   `mod-declarations`) against the `:nodes` of the same answer.

   A file with no reported declaration is not a target: nothing can be
   resolved there. `:from` is the declaration's node AT the file's own module
   and without a parent, so a same-named member of an inline module or an
   impl cannot stand in for it."
  [{:keys [nodes]} decls-by-file]
  (let [module-of-file (file-module nodes)
        files (set (keys module-of-file))
        decl-node (into {} (comp (remove :parent)
                                 (filter #(= (:module %) (module-of-file (:file %))))
                                 (map (fn [n] [[(:file n) (:name n)] (:id n)])))
                        nodes)]
    (into []
          (for [[file decls] (sort-by key decls-by-file)
                {:keys [name line path-attr?]} decls
                :when (not path-attr?)
                :let [to (module-of-file (resolve-mod file name files))
                      from (decl-node [file name])]
                :when (and to from)]
            (cond-> {:from from :to to :rel :imports}
              line (assoc :line line))))))
