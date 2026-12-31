;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.index
  "A whole crate's declarations, as hive-shape's IndexAnswer.

   Answers `IndexAnswer | {:error :reason}` and NEVER dies. A helper process
   that crashes is neither, and a consumer cannot tell that apart from an
   empty crate: that happened once, the Go tier's indexer
   segfaulting mid-scan while the run reported success.

   `:edges` ARE `:imports` ONLY, AND THAT IS A STATED LIMIT RATHER THAN A
   MEASUREMENT. A file-scope `mod <name>;` names its file by a rule the
   compiler owns, so those edges are minted (`hive-shape-rust.calc.mod-edges`).
   Resolving a CALL or a `use` means resolving through modules, re-exports,
   traits, generics and macro expansion; a resolver that guesses produces a
   well-formed edge pointing at the WRONG declaration, which every layer
   downstream then acts on. An absent edge class is legible, a wrong edge is
   not. Read this docstring rather than inferring from the edge count that
   the crate makes no calls."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-rust.boundary.rustast :as rustast]
            [hive-shape-rust.calc.ids :as ids]
            [hive-shape-rust.calc.mod-edges :as mod-edges]
            [hive-shape-rust.parse :as parse]
            [hive-shape-rust.port :as port]
            [hive-shape-rust.policy.kind :as kind]))

(defn- node-of
  "One helper declaration -> an IndexNode.

  `:label` is the declaration's KIND, not its name: a consumer maps it to its
  own kind vocabulary, and `:name` plus `:parent` already carry the naming."
  [d]
  (cond-> {:id (:id d)
           :label (kind/index-label-for (:tag d) (seq (:container d)))
           :name (:name d)
           :module (:module d)
           :file (:file d)
           :line (:line d)
           :end-line (:end-line d)
           :exported (boolean (:exported d))
           :test (boolean (:test d))}
    (seq (:container d)) (assoc :parent (:container d))))

(defn- decls-by-file
  "Root-relative file -> that file's `mod-declarations`, for every file a
   node was reported in. A file that cannot be read contributes nothing: the
   edge is dropped rather than guessed."
  [root nodes]
  (into {}
        (keep (fn [f]
                (try [f (mod-edges/mod-declarations (slurp (io/file (str root) f)))]
                     (catch Exception _ nil))))
        (distinct (map :file nodes))))

(defn- package-of
  "One helper file entry -> an IndexPackage.

   A Rust file is one module, so `:files` is always 1. `:errors` is omitted
   rather than sent empty: an empty vector would claim a check that did not
   run."
  [p files-with-errors]
  (let [errs (get files-with-errors (:file p))]
    (cond-> {:module (:name p)
             :dir (or (some-> (:file p) (str/replace #"/[^/]*$" "")) "")
             :name (:name p)
             :files 1
             :test-files 0}
      (seq errs) (assoc :errors (vec errs)))))

(defn index-module
  "Index `root`. With `{:probe? true}` answers `{:available? bool}` without
   indexing anything. `:edges` are the `:imports` edges the crate's
   `mod <name>;` declarations resolve to, and nothing else."
  [root opts]
  (let [host (or (:host opts) rustast/host)]
    (if (:probe? opts)
      {:available? (parse/available? host)}
      (let [raw (port/index-of host root)]
        (if (:error raw)
          raw
          (let [nodes (mapv node-of (ids/uniquify (:nodes raw)))
                edges (mod-edges/edges {:nodes nodes} (decls-by-file root nodes))
                errs (:errors raw)
                by-file (reduce (fn [m e] (update m (:file e) (fnil conj []) (:reason e)))
                                {} errs)]
            {:root (str root)
             :language :rust
             :packages (mapv #(package-of % by-file) (:packages raw))
             :nodes nodes
             :edges edges
             :errors (mapv #(str (:file %) ": " (:reason %)) errs)
             :stats {:nodes (count nodes)
                     :packages (count (:packages raw))
                     :edges (count edges)
                     :errors (count errs)}}))))))
