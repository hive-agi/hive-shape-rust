;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.refs
  "Every site of one indexed declaration, as hive-shape's RefsAnswer.

   Sites are `[col, end-col)` on a 1-based line, which is what makes a rename
   a splice rather than a search. Exactly one site is `:def`.

   RESOLUTION IS LEXICAL, and that is a stated limit. A site is an IDENTIFIER
   TOKEN whose text equals the declaration's name, so a name inside a string
   or a comment is not a hit; two declarations sharing a bare name across
   containers DO share their `:use` sites. What the answer never does is point
   at the wrong declaration and claim precision: the sites are reported as
   what they are, and the definition among them is the only one resolved."
  (:require [clojure.string :as str]
            [hive-shape-rust.boundary.rustast :as rustast]
            [hive-shape-rust.calc.ids :as ids]
            [hive-shape-rust.port :as port]))

(defn refs
  "Every site of `id` under `root`, addressed by the id `index-module` minted."
  [root id opts]
  (let [host (or (:host opts) rustast/host)
        raw (port/sites-of host root id)]
    (if (:error raw)
      raw
      (let [nm (or (:name raw) (:name (ids/parse id)) (str id))]
        {:root (str root)
         :id (str id)
         :name nm
         :sites (mapv (fn [s]
                        {:file (:file s)
                         :line (:line s)
                         :col (:col s)
                         :end-col (:end-col s)
                         :kind (:kind s)
                         :text nm})
                      (:sites raw))
         :errors (mapv #(str (:file %) ": " (:reason %)) (:errors raw))}))))

(defn def-site
  "The one `:def` site among an answer's sites, or nil."
  [answer]
  (first (filter (comp #{:def} :kind) (:sites answer))))

(defn shared-name?
  "True when `id`'s bare name is declared more than once under `root`.

   The honest companion to a lexical answer: a caller planning a rename can
   ask whether the sites it is about to splice are unambiguous, instead of
   discovering that they were not."
  [index id]
  (let [nm (:name (ids/parse id))]
    (< 1 (count (filter #(= nm (:name %)) (:nodes index))))))

(defn describe-limit
  "One line naming what this answer is and is not, for a report."
  [answer]
  (str (count (:sites answer)) " lexical site(s) for " (:name answer)
       "; identifier tokens only, not resolved through modules or traits"
       (when (seq (:errors answer))
         (str "; " (count (:errors answer)) " file(s) unread: "
              (str/join ", " (:errors answer))))))
