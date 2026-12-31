;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.evidence
  "The Rust tier's `:evidence` entries: what a declaration's TYPES and BODY
   are, in the two shapes hive-shape's verification ladder derives from.

   `contract` answers a `fn`'s own signature as ONE malli function schema;
   `lower` answers its body in hive-shape's Clojure-shaped kernel surface.
   Both are pure and total over the declaration's `:src` text, which is the
   only place a Rust signature exists on this side of the AST port; the
   reading is `hive-shape-rust.calc.rustsig`'s.

   Neither judges provability. `hive-shape.lang.evidence` derives `provable?`
   and `lift` over the pair, against the kernel's own vocabulary."
  (:require [hive-shape-rust.calc.rustsig :as rustsig]
            [malli.core :as m]))

(defn contract
  "`decl`'s own signature as one malli function schema, or nil.

   nil when `decl` is not a Rust function declaration, or is one whose
   parameters this reader cannot all NAME: a pattern parameter `(x, y)` binds
   no single symbol a contract slot could be checked against. A receiver
   (`self`, `&self`) is one slot whose type is its own spelling, unmapped, so
   a method's contract has a named hole rather than a hidden argument. A
   type spelling outside `rustsig/type->schema`'s table becomes `:any` and is
   named in `:unmapped`; the unit return `()` is among them."
  ([decl] (contract decl nil))
  ([decl _opts]
   (when-let [{:keys [params ret]} (rustsig/dissect (:src decl))]
     (when (every? (comp rustsig/identifier? first) params)
       (let [parts (mapv (comp rustsig/type->schema second) params)
             r     (rustsig/type->schema ret)]
         {:schema   [:=> (into [:cat] (map :schema) parts) (:schema r)]
          :unmapped (into (into [] (mapcat :unmapped) parts) (:unmapped r))
          :arity    (count params)})))))

(defn lower
  "`decl`'s body in the kernel surface, or `{:error ...}`.

   The fragment is one expression, `return expr;`, and `if c { .. } else
   { .. }` chains, with a call of the declaration's own name for recursion.
   A `let`, a loop, a `match`, a method call, a macro, a second statement:
   each answers `{:error :unsupported-construct :construct ...}` and never a
   partial form."
  ([decl] (lower decl nil))
  ([decl _opts]
   (let [sig (rustsig/dissect (:src decl))]
     (cond
       (nil? sig) {:error :no-signature}
       (nil? (:body sig)) {:error :no-body}
       (not (every? (comp rustsig/identifier? first) (:params sig)))
       {:error :unsupported-construct :construct :pattern-parameter}
       :else
       (let [r (rustsig/lower-body (:body sig) (:name sig))]
         (if (:error r)
           r
           {:name   (symbol (:name sig))
            :params (mapv (comp symbol first) (:params sig))
            :body   (:form r)}))))))

(m/=> contract [:function
                [:=> [:cat :map] [:maybe :map]]
                [:=> [:cat :map :any] [:maybe :map]]])
(m/=> lower [:function
             [:=> [:cat :map] :map]
             [:=> [:cat :map :any] :map]])
