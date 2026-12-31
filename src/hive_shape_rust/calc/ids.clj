;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.calc.ids
  "Declaration ids: minting, reading and the uniqueness guarantee.

       <module path>/<container>.<name>       container may be empty
       <module path>/<Type#Trait>.<name>      a trait impl
       <module path>/impl:<container>         an impl block, which has no name
       <id>~2                                 a later holder of a taken id

   `uniquify` is what makes ids unique, structurally rather than case by case.

   Why this shape: an earlier design decision."
  (:require [clojure.string :as str]))

(def ^:const container-sep
  "What separates a container from the name it holds."
  ".")

(def ^:const trait-sep
  "What separates an implementing type from the trait it implements."
  "#")

(def ^:const module-sep
  "What separates the module path from the declaration within it."
  "/")

(def ^:const dup-sep
  "What separates an id from its disambiguating ordinal."
  "~")

(defn mint
  "`module`, `container` and `name` -> the id.

   A blank container yields a module-level id; a blank module is legal and
   yields a leading separator, which is what a snippet parsed without a root
   produces."
  [module container name]
  (if (str/blank? container)
    (str module module-sep name)
    (str module module-sep container container-sep name)))

(defn parse
  "An id -> `{:module :container :name}`, or nil. The inverse of `mint`.
   A `~n` ordinal is bookkeeping and parses to the same parts as the id it
   disambiguates."
  [id]
  (let [s (str id)
        i (str/index-of s module-sep)]
    (when i
      (let [module (subs s 0 i)
            rest* (subs s (inc i))
            rest* (if-let [j (str/index-of rest* dup-sep)] (subs rest* 0 j) rest*)
            k (str/last-index-of rest* container-sep)]
        (if k
          {:module module
           :container (subs rest* 0 k)
           :name (subs rest* (inc k))}
          {:module module :container "" :name rest*})))))

(defn container-of
  "The container string for an impl block: `Type`, or `Type#Trait`."
  [type-name trait-name]
  (if (str/blank? trait-name)
    (str type-name)
    (str type-name trait-sep trait-name)))

(defn impl-name
  "The pseudo-name an `impl` block is addressed by."
  [container]
  (str "impl:" container))

(defn uniquify
  "Give every declaration in `decls` an id nothing else in `decls` holds.

   The FIRST holder keeps its id unchanged; later holders take `~2`, `~3` in
   source order. Postcondition: `(unique? (uniquify decls))`."
  [decls]
  (first
   (reduce (fn [[out seen] d]
             (let [id (:id d)
                   n (get seen id 0)
                   id' (if (zero? n) id (str id dup-sep (inc n)))]
               [(conj out (assoc d :id id'))
                (assoc seen id (inc n))]))
           [[] {}]
           decls)))

(defn unique?
  "True when no two declarations in `decls` share an id."
  [decls]
  (let [ids (map :id decls)]
    (= (count ids) (count (set ids)))))
