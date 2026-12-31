;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.calc.lines
  "Line arithmetic over source text. Pure CALCULATIONS: text and numbers in,
   text and numbers out, no file, subprocess, clock or registry.

   Lines are 1-based and INCLUSIVE at both ends, matching hive-shape's
   `{:start-line n :end-line n}` extent."
  (:require [clojure.string :as str]))

(defn split-lines*
  "`s` -> its lines, KEEPING a trailing empty line, which
   `clojure.string/split-lines` drops."
  [s]
  (str/split (str s) #"\n" -1))

(defn line-count
  "How many lines `s` has, under `split-lines*`."
  [s]
  (count (split-lines* s)))

(defn slice
  "Lines `[start, end]` of `s`, 1-based inclusive, joined back.
   Out-of-range coordinates CLAMP; never throws."
  [s start end]
  (let [ls (split-lines* s)
        n (count ls)]
    (if (or (< end 1) (> start n) (> start end))
      ""
      (str/join "\n" (subvec (vec ls) (max 0 (dec start)) (min n end))))))

(defn splice
  "`s` with lines `[start, end]` replaced by `replacement`.

   `replacement` is spliced as TEXT and may carry any number of lines.
   nil DELETES the range; the empty string replaces it with ONE empty line.
   The two are different answers and must not be conflated: `(seq \"\")` is
   nil, so testing truthiness here silently turns a replace into a delete."
  [s start end replacement]
  (let [ls (vec (split-lines* s))
        n (count ls)
        a (max 0 (dec start))
        b (min n end)
        head (subvec ls 0 (min a n))
        tail (subvec ls (max a b) n)
        mid (when (some? replacement) (split-lines* replacement))]
    (str/join "\n" (concat head mid tail))))

(defn blank-line?
  "True when line `n` of `s` exists and holds only whitespace."
  [s n]
  (let [ls (split-lines* s)]
    (and (pos? n)
         (<= n (count ls))
         (str/blank? (nth ls (dec n))))))

(defn with-separator
  "Widen `[start, end]` over ONE adjacent blank line, forward first, then
   backward. Without it a delete leaves the double blank line rustfmt
   collapses, and `verify` then refuses the tier's own edit."
  [s start end]
  (cond
    (blank-line? s (inc end)) [start (inc end)]
    (blank-line? s (dec start)) [(dec start) end]
    :else [start end]))

(defn ends-with-newline?
  "True when `s` ends in a newline, which is what rustfmt always writes."
  [s]
  (str/ends-with? (str s) "\n"))

(defn ensure-trailing-newline
  "`s` with exactly one trailing newline."
  [s]
  (str (str/trimr (str s)) "\n"))

(defn contains-extent?
  "True when `[start, end]` is a real, in-range extent of `s`."
  [s start end]
  (let [n (line-count s)]
    (and (pos-int? start) (pos-int? end) (<= start end) (<= end n))))
