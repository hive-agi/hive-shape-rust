;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.descriptor
  "What hive-shape-rust can do for Rust, published as a VALUE.

   Requires no other namespace of this library, registers nothing, calls
   nothing at load. Reading it costs a var deref.

   Entry points are SYMBOLS, not vars: a var would load the namespace it
   points at. The consumer resolves them itself, at call time."
  (:require [hive-shape.lang.schema :as ls]))

(def descriptor
  "hive-shape-rust's tier, as data.

   `:formatter` names rustfmt as an ORACLE, not a dependency. Unlike
   `zig fmt`, rustfmt is NOT a function of the source alone: it reads the
   nearest `rustfmt.toml` up the tree and obeys `--edition`. So the render law
   holds only relative to a config, and `:verify`'s answer names the one it
   measured under.

   `:parse` is CONDITIONAL: it answers where the syn helper can be compiled.
   The entry is named unconditionally because a descriptor states a
   capability, not a machine's current ability to exercise it;
   `hive-shape-rust.parse/available?` is the runtime probe.

   `:index` walks a crate and answers hive-shape's IndexAnswer with `:edges`
   always empty, which is a stated limit and not a measurement.

   `:refs` answers every SITE of one indexed declaration, addressed by the id
   `:index` minted, matched lexically at token level.

   `:evidence` states what a declaration's TYPES and BODY are: `:contract`
   answers a `fn`'s own signature as one malli function schema and `:lower`
   its body in hive-shape's kernel surface, both read from the declaration's
   `:src`, the only place a Rust signature exists on this side of the AST
   port. Neither judges provability; `hive-shape.lang.evidence` derives
   `provable?` and `lift` from the pair."
  {:language   :rust
   :extensions #{"rs"}
   :comment    {:line "//" :block ["/*" "*/"]}
   :render     {:file 'hive-shape-rust.render/render-file
                :node 'hive-shape-rust.render/render}
   :extent     'hive-shape-rust.edit/decl-extent
   :edit       {:replace-decl      'hive-shape-rust.edit/replace-decl
                :replace-decl-with 'hive-shape-rust.edit/replace-decl-with
                :insert-decl-after 'hive-shape-rust.edit/insert-decl-after
                :delete-decl       'hive-shape-rust.edit/delete-decl}
   :verify     'hive-shape-rust.edit/verify
   :validate   'hive-shape-rust.schema/node?
   :formatter  {:command "rustfmt" :role :oracle}
   :parse      'hive-shape-rust.parse/parse
   :index      'hive-shape-rust.index/index-module
   :refs       'hive-shape-rust.refs/refs
   :check      'hive-shape-rust.edit/check-module
   :pattern    'hive-shape-rust.rewrite/pattern
   :imports    'hive-shape-rust.imports/edit-imports
   :evidence   {:contract 'hive-shape-rust.evidence/contract
                :lower    'hive-shape-rust.evidence/lower}})

(defn valid-descriptor?
  "True iff `d` conforms to hive-shape's LangTier.

   The schema is hive-shape's: a tier carrying its own copy could drift from
   the registry that admits it."
  [d]
  (ls/valid-tier? d))

(defn entry-symbols
  "Every symbol `d` names, in one flat vector. Pure.

   Delegates to hive-shape, so an entry point added to LangTier is enumerated
   here without editing this fn."
  [d]
  (ls/entry-symbols d))
