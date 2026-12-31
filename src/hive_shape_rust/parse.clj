;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.parse
  "Rust source text -> node. The inverse of `hive-shape-rust.render`.

   Answers only where the syn helper can be compiled. That is a runtime
   condition, not a capability claim: the descriptor names this entry
   unconditionally and `available?` is the probe."
  (:require [hive-shape-rust.boundary.rustast :as rustast]
            [hive-shape-rust.calc.ids :as ids]
            [hive-shape-rust.policy.kind :as kind]
            [hive-shape-rust.port :as port]))

(defn available?
  "True iff a Rust AST can be read right now. Never throws."
  ([] (available? rustast/host))
  ([host] (port/available? host)))

(defn promote-decl
  "One helper declaration -> a node.

   `:src` is the declaration's exact bytes, so the node renders back to what
   it came from whether or not its kind is modelled structurally.
   `:structured?` is false until a promoter for that kind exists, and the
   parse probe reports it SEPARATELY from round trip: a tier can be
   byte-faithful and structurally empty at once."
  [d]
  (cond-> {:id (str (:id d))
           :kind (kind/tag->kind (:tag d))
           :tag (str (:tag d))
           :name (str (:name d))
           :container (str (:container d))
           :module (str (:module d))
           :src (str (:src d))
           :line (:line d)
           :end-line (:end-line d)
           :exported (boolean (:exported d))
           :test (boolean (:test d))}
    (:file d) (assoc :file (:file d))))

(defn parse
  "Rust source -> the file node, or a map carrying `:error`.

   A parse failure is a VALUE: bad input is the normal case for a parser."
  ([source] (parse source nil))
  ([source opts]
   (let [host (or (:host opts) rustast/host)
         a (port/ast-of host source)]
     (if (:error a)
       a
       {:kind :rust/file
        :src (:src a)
        :decls (ids/uniquify (mapv promote-decl (:decls a)))}))))

(defn parse-module
  "Probe or read a crate root.

   With `{:probe? true}` answers `{:available? bool}` WITHOUT parsing, which
   lets a consumer decide whether to offer the tier without paying for a scan."
  [root opts]
  (let [host (or (:host opts) rustast/host)]
    (if (:probe? opts)
      {:available? (available? host)}
      (port/index-of host root))))
