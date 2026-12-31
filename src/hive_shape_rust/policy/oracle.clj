;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.policy.oracle
  "The render law, asked of an oracle. A POLICY over two ports.

   `(format-source (format-source s)) = (format-source s)` is what licenses
   rendering without shelling out. It holds only RELATIVE TO A CONFIG, so
   every answer here carries the ProjectFacts it was measured under.

   Depends on `port`, never on `boundary`: the implementations arrive as
   arguments."
  (:require [hive-shape-rust.port :as port]))

(def ^:const default-path
  "The path facts are resolved for when a caller supplies only text.

   Named rather than nil so the resolution is visible in an answer: a snippet
   is formatted as if it lived here, which is nowhere, which means defaults."
  "snippet.rs")

(defn facts-of
  "The ProjectFacts for `opts`, resolving through `src` when not supplied.

   `opts` may carry `:facts` outright, or `:path` to resolve from."
  [src opts]
  (or (:facts opts)
      (port/facts-for src (or (:path opts) default-path))))

(defn formatted
  "`source` under `facts` -> the oracle's answer, `{:source ...}` or `{:error ...}`."
  [fmt source facts]
  (port/format-source fmt source facts))

(defn clean?
  "Is `source` already what the oracle would produce?

   Answers `{:ok bool :oracle facts}`, or the oracle's `{:error ...}` widened
   with `:oracle`. Cleanliness is DERIVED from the formatted text, never asked
   as a separate question, so the two cannot disagree."
  [fmt source facts]
  (let [a (formatted fmt source facts)]
    (if (:error a)
      (assoc a :oracle facts)
      {:ok (= (:source a) source)
       :oracle facts
       :expected (:source a)})))

(defn law-holds?
  "Does the render law hold for `source` under `facts`?

   `(fmt (fmt s)) = (fmt s)`: formatting a formatted thing changes nothing.
   This is the law itself rather than a claim about one file, and a tier whose
   oracle fails it cannot render without shelling out at all."
  [fmt source facts]
  (let [once (formatted fmt source facts)]
    (if (:error once)
      (assoc once :oracle facts)
      (let [twice (formatted fmt (:source once) facts)]
        (if (:error twice)
          (assoc twice :oracle facts)
          {:ok (= (:source once) (:source twice)) :oracle facts})))))
