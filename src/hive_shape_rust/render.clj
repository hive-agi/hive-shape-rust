;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.render
  "node -> Rust source text. Pure; no oracle, no file, no subprocess.

   rustfmt aligns no run, so this is an ordinary recursive builder with no
   column bookkeeping. `render-kind` is a defmulti because the kind set is
   open at the edges: a promoter for a new kind registers a method and nothing
   here changes."
  (:require [clojure.string :as str]
            [hive-shape-rust.calc.lines :as lines]
            [hive-shape-rust.policy.kind :as kind]))

(def ^:const indent-unit
  "One level of indentation. rustfmt's default is four spaces."
  "    ")

(defn indent
  "`s` with every non-blank line prefixed by `n` levels of `indent-unit`."
  [n s]
  (let [pad (apply str (repeat n indent-unit))]
    (->> (lines/split-lines* s)
         (map #(if (str/blank? %) % (str pad %)))
         (str/join "\n"))))

(defn terminator
  "The punctuation a declaration of `kind` ends with: `\"\"` or `\";\"`."
  [k]
  (if (contains? kind/brace-terminated k) "" ";"))

(defmulti render-kind
  "Render one node, dispatching on `:kind`.

   The extension point. A method registered for a kind takes precedence over
   the default, which emits the node's own `:src`."
  :kind)

(defmethod render-kind :default
  [node]
  (or (:src node) ""))

(defn render
  "One node -> its source text. Total: an unrenderable node answers \"\"."
  [node]
  (cond
    (nil? node) ""
    (string? node) node
    (map? node) (render-kind node)
    :else ""))

(defn render-file
  "A file node -> its source text.

   Prefers the file's own `:src`. Reassembling a parsed file from its
   declarations DROPS everything the declarations do not carry: `//` comments,
   blank lines, inner attributes. Falling back to that only when there is no
   `:src` keeps the round trip byte-faithful for a file that was parsed, while
   still answering for one that was built."
  [file]
  (cond
    (nil? file) ""
    (string? file) file
    (some? (:src file)) (:src file)
    (seq (:decls file)) (lines/ensure-trailing-newline
                         (str/join "\n\n" (map render (:decls file))))
    :else ""))
