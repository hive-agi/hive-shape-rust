;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.schema
  "The tier's DOMAIN: its value objects, as malli schemas. One definition per
   shape; every contract elsewhere is a projection of one of these.

   `:kind` is CLOSED (this tier's vocabulary) and `:tag` is OPEN (syn's, which
   grows when syn does). Every Decl carries `:src`, its own exact bytes;
   `:structured?` says separately whether anything above the bytes was
   promoted."
  (:require [hive-shape-rust.policy.kind :as kind]
            [malli.core :as m]))

(def Kind
  "One of the tier's kinds, or the honest absence of one."
  (into [:enum :rust/unknown] (sort kind/kinds)))

(def Tag
  "A syn `Enum::Variant` tag. Open, because syn's universe grows."
  [:string {:min 1}])

(def Extent
  "A declaration's span, 1-based and inclusive at both ends. hive-shape's
   spelling: a `[start end]` vector here throws inside every TCK law."
  [:map {:closed true}
   [:start-line pos-int?]
   [:end-line pos-int?]])

(def Decl
  "One declaration, as the tier answers it."
  [:map
   [:id :string]
   [:kind Kind]
   [:tag Tag]
   [:name :string]
   [:container :string]
   [:module :string]
   [:src :string]
   [:line pos-int?]
   [:end-line pos-int?]
   [:exported :boolean]
   [:test :boolean]
   [:structured? {:optional true} :boolean]])

(def Node
  "What `:validate` admits: a Decl, or a whole file."
  [:or
   Decl
   [:map
    [:kind [:= :rust/file]]
    [:src :string]
    [:decls {:optional true} [:sequential Decl]]]])

(def Edition
  "A rust edition rustfmt accepts. Closed on purpose."
  [:enum "2015" "2018" "2021" "2024"])

(def ProjectFacts
  "What a path's own crate says about how it must be read. A nil
   `:config-path` MEANS no rustfmt.toml governs the path, which is a different
   oracle from one that does."
  [:map {:closed true}
   [:edition Edition]
   [:config-path [:maybe :string]]
   [:crate-root [:maybe :string]]
   [:workspace-root [:maybe :string]]])

(def Site
  "One occurrence of a name, as `refs` answers it."
  [:map
   [:file :string]
   [:line pos-int?]
   [:col pos-int?]
   [:end-col pos-int?]
   [:kind [:enum :def :use]]
   [:text {:optional true} :string]])

(def VerifyAnswer
  "What `verify` answers. `:oracle` carries the ProjectFacts it measured
   under, without which the answer is not falsifiable."
  [:map
   [:ok :boolean]
   [:oracle {:optional true} ProjectFacts]
   [:reason {:optional true} :keyword]
   [:detail {:optional true} :string]])

(defn node?
  "True iff `x` is a Node. The descriptor's `:validate` entry. Never throws."
  [x]
  (try (m/validate Node x)
       (catch Exception _ false)))

(defn decl?
  "True iff `x` is a Decl."
  [x]
  (try (m/validate Decl x)
       (catch Exception _ false)))

(defn extent?
  "True iff `x` is an Extent."
  [x]
  (try (m/validate Extent x)
       (catch Exception _ false)))

(defn facts?
  "True iff `x` is ProjectFacts."
  [x]
  (try (m/validate ProjectFacts x)
       (catch Exception _ false)))
