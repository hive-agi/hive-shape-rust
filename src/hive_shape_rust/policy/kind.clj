;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.policy.kind
  "syn tag -> the tier's kind. A POLICY: pure, but it encodes a choice.

   Kinds are the tier's vocabulary, tags are syn's; this is the one place the
   two meet. The mapping is total over `vocab/declaration-tags` and `unmapped`
   is the gate on that. An unknown tag answers `:rust/unknown`, never nil."
  (:require [clojure.string :as str]
            [hive-shape-rust.vocab :as vocab]))

(def ^:private by-suffix
  "Variants meaning the same thing whichever enum they arrive through."
  {"Fn" :rust/fn
   "Const" :rust/const
   "Static" :rust/static
   "Type" :rust/type-alias
   "Macro" :rust/macro
   "Verbatim" :rust/verbatim})

(def ^:private by-tag
  "Variants that mean something specific to the enum they belong to."
  {"Item::Enum" :rust/enum
   "Item::ExternCrate" :rust/extern-crate
   "Item::ForeignMod" :rust/extern-block
   "Item::Impl" :rust/impl
   "Item::Mod" :rust/mod
   "Item::Struct" :rust/struct
   "Item::Trait" :rust/trait
   "Item::TraitAlias" :rust/trait-alias
   "Item::Union" :rust/union
   "Item::Use" :rust/use})

(defn suffix
  "`\"Item::Fn\"` -> `\"Fn\"`. A tag with no `::` is its own suffix."
  [tag]
  (let [s (str tag)]
    (if-let [i (str/last-index-of s "::")]
      (subs s (+ i 2))
      s)))

(defn tag->kind
  "A syn tag -> the tier's kind, or `:rust/unknown`.

   Tag-specific first, then the suffix collapse. Never nil: a caller reading
   this into a node needs a value, and `:rust/unknown` is one it can count."
  [tag]
  (let [t (str tag)]
    (or (by-tag t)
        (by-suffix (suffix t))
        :rust/unknown)))

(def kinds
  "Every kind this policy can produce, excluding `:rust/unknown`."
  (into (set (vals by-tag)) (vals by-suffix)))

(def index-label
  "Tier kind -> the label an INDEX CONSUMER reads off `IndexNode :label`.

  A kind absent here is deliberately unlabelled: `use`, `extern crate` and
  `verbatim` are not declarations a caller navigates to, and a consumer that
  maps labels to its own kinds drops what it does not recognise."
  {:rust/struct     "Struct"
   :rust/enum       "Type"
   :rust/union      "Type"
   :rust/type-alias "Type"
   :rust/trait      "Interface"
   :rust/trait-alias "Interface"
   :rust/const      "Constant"
   :rust/static     "Constant"
   :rust/mod        "Module"
   :rust/impl       "Class"
   :rust/macro      "Function"
   :rust/fn         "Function"})

(defn index-label-for
  "The `:label` for a declaration tagged `tag`, sitting inside `container?`.

  A `fn` inside an impl or trait is a Method; everywhere else the kind alone
  decides. Never nil, so `IndexNode`'s required `:label` is always satisfied."
  [tag container?]
  (let [k (tag->kind tag)]
    (cond
      (and container? (= :rust/fn k)) "Method"
      :else (get index-label k "Other"))))

(def unmapped
  "Declaration tags syn declares that this policy does not map. Empty is the
   invariant; non-empty names what a syn upgrade introduced."
  (into (sorted-set)
        (remove #(not= :rust/unknown (tag->kind %)))
        vocab/declaration-tags))

(def ^:const brace-terminated
  "Kinds whose source form ends in `}` and therefore takes NO trailing `;`."
  #{:rust/fn :rust/impl :rust/mod :rust/trait :rust/enum :rust/extern-block :rust/union})
