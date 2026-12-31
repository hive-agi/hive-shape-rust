;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.port
  "The tier's ports: the seams every impure capability enters through.

   Protocols only, no requires, so load order cannot break.
   Role-sized: `satisfies?` is the capability probe.

   Why three and not one: an earlier design decision.")

(defprotocol IAstSource
  "Rust SOURCE TEXT -> a `syn` tree as data. Text, not a path."
  (available? [host]
    "True iff this host can answer right now. Never throws.")
  (ast-of [host source]
    "Rust source -> the tree as data, or a map carrying `:error`.
     A failure is a value; parse errors are not exceptional here.")
  (index-of [host root]
    "Every declaration under `root`, or a map carrying `:error`.")
  (sites-of [host root id]
    "Every site of the declaration `id` under `root`, or `{:error ...}`."))

(defprotocol IFormatter
  "The formatter, as an ORACLE. Cleanliness is DERIVED from `format-source`,
   never asked separately, so the two cannot disagree."
  (formatter-available? [fmt]
    "True iff the formatter can run right now. Never throws.")
  (format-source [fmt source facts]
    "Rust source + the ProjectFacts governing it -> `{:source formatted}`, or
     `{:error ...}`. `facts` is required: the same bytes format differently
     under a different edition or rustfmt.toml."))

(defprotocol IProjectFacts
  "What a path's own crate says about how it must be read."
  (facts-for [src path]
    "A .rs path -> ProjectFacts. TOTAL: a path outside any crate answers the
     documented defaults, never an error."))
