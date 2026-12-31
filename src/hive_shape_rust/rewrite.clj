;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.rewrite
  "The pattern half of a structural rewrite: a Rust snippet whose placeholder
   identifiers become holes. The matching itself is hive-shape's.

   A placeholder is any identifier matching `__[a-z][a-z0-9_]*`, and it binds
   in EVERY identifier position, a declaration's own name and a parameter's
   name included, because the snippet is read as TOKENS rather than through a
   typed walk. The cost of that uniformity: a placeholder cannot stand for a
   whole statement or block, only for an identifier-shaped token.

   `:role` is DERIVED from the snippet, never taken from the caller."
  (:require [clojure.string :as str]))

(def placeholder
  "An identifier that is a hole. Two leading underscores, which no Rust
   standard-library name uses and which rustfmt leaves alone."
  #"__[a-z][a-z0-9_]*")

(defn holes
  "Every placeholder in `snippet`, as keywords, without the underscores."
  [snippet]
  (into #{} (map #(keyword (subs % 2))) (re-seq placeholder snippet)))

(def ^:private decl-head
  "The keywords a top-level Rust declaration can begin with, after an optional
   `pub`, `unsafe`, `async`, `const` or `extern` qualifier."
  #"^(?:pub(?:\([^)]*\))?\s+)?(?:default\s+)?(?:unsafe\s+)?(?:async\s+)?(?:extern\s+(?:\"[^\"]*\"\s+)?)?(?:fn|struct|enum|trait|impl|mod|type|union|use|static|const|macro_rules!)\b")

(defn- role-of
  "What `snippet` reads as: a declaration, a statement, or an expression.

   Syntactic, not a parse: a snippet that is none of these still gets the
   weakest role rather than a refusal."
  [snippet]
  (let [s (str/trim snippet)]
    (cond
      (re-find decl-head s) :decl
      (str/ends-with? s ";") :stmt
      :else :expr)))

(defn pattern
  "Read `snippet` as form data with holes, answering a PatternAnswer.

   Blank or non-string input is refused as a VALUE: a pattern that matches
   everything gates nothing."
  [snippet _opts]
  (cond
    (not (string? snippet))
    {:error :pattern/not-source
     :reason (str "expected a source string, got " (type snippet))}

    (str/blank? snippet)
    {:error :pattern/blank
     :reason "a blank snippet would match everything, which gates nothing"}

    :else
    (let [h (holes snippet)]
      {:node {:kind :rust/pattern :src snippet :holes h}
       :role (role-of snippet)
       :holes h})))
