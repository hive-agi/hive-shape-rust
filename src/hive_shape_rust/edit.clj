;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.edit
  "Extents, the four edit operations, the verify postcondition and the module
   gate.

   The ports arrive through vars, so a caller rebinds `*formatter*` or
   `*facts-source*` and the seam resolves at call time. Nothing here names a
   subprocess."
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-rust.boundary.project :as project]
            [hive-shape-rust.boundary.rustfmt :as rustfmt]
            [hive-shape-rust.calc.lines :as lines]
            [hive-shape-rust.policy.oracle :as oracle]
            [hive-shape-rust.render :as render]))

(def ^:dynamic *formatter*
  "The `IFormatter` edits are held to. Rebind to substitute the oracle."
  rustfmt/oracle)

(def ^:dynamic *facts-source*
  "The `IProjectFacts` used when a caller supplies no `:facts`."
  project/source)

;; =============================================================================
;; Verify
;; =============================================================================

(defn facts-for
  "The ProjectFacts to measure under, from `opts` or resolved."
  [opts]
  (oracle/facts-of *facts-source* opts))

(defn formatted?
  "True iff the oracle would leave `source` alone. nil when it could not look."
  ([source] (formatted? source nil))
  ([source opts]
   (let [a (oracle/clean? *formatter* source (facts-for opts))]
     (when-not (:error a) (:ok a)))))

(defn- check-of
  "Which check an oracle answer failed: `:parse` when rustfmt refused the
   text outright, `:format` when it parsed but would be rewritten, `:toolchain`
   when rustfmt could not run. nil when the answer is clean."
  [a]
  (cond
    (= :rustfmt/refused (:error a)) :parse
    (:error a) :toolchain
    (:ok a) nil
    :else :format))

(defn- blame
  "The sentence saying whose failure `check` is. `input-check` is the same
   question asked of the ORIGINAL source, or `:unknown` when none was given."
  [check facts input-check]
  (let [what (case check
               :parse (str "rustfmt (edition " (:edition facts) ") could not parse")
               :format "rustfmt would reformat")]
    (cond
      (= :unknown input-check) (str what " this source")
      (= check input-check) (str what " the candidate, and the ORIGINAL already"
                                 " failed the same check, so this failure predates the edit")
      :else (str what " the candidate while the ORIGINAL passed this check,"
                 " so the edit introduced it"))))

(defn verify
  "Source -> the source, or a map carrying `:error`.

   The tier's `:verify` entry, and the postcondition every edit re-asserts.
   A refusal names the `:oracle` it measured under, without which the reader
   cannot tell the source being dirty from this tier being misconfigured.

   A refusal also names the `:check` that failed (`:parse` or `:format`).
   When `opts` carries `:input`, the source the edit started from, the same
   check is asked of it and `:input-failed?` says whether it already failed:
   a failure the original already had is reported as pre-existing and never
   blamed on the edit. The error keyword follows: `:input-not-parseable` and
   `:input-not-formatted` for a pre-existing failure, `:rustfmt/refused` and
   `:not-formatted` for one the edit introduced."
  ([source] (verify source nil))
  ([source opts]
   (let [facts (facts-for opts)
         a (oracle/clean? *formatter* source facts)
         check (check-of a)]
     (case check
       nil source
       :toolchain a
       (let [input (:input opts)
             in-check (if (string? input)
                        (check-of (oracle/clean? *formatter* input facts))
                        :unknown)
             pre? (= check in-check)]
         (cond-> {:error (case [check pre?]
                           [:parse true] :input-not-parseable
                           [:parse false] :rustfmt/refused
                           [:format true] :input-not-formatted
                           [:format false] :not-formatted)
                  :reason (blame check facts in-check)
                  :check check
                  :oracle facts}
           (not= :unknown in-check) (assoc :input-failed? pre?)
           (= :parse check) (assoc :detail (:reason a))
           (= :format check) (assoc :formatted (:expected a))))))))

;; =============================================================================
;; Extent
;; =============================================================================

(defn- code-of
  "`line` with its `//` comment and the insides of its string literals
   removed, so brace counting sees only structure."
  [line]
  (let [n (count line)]
    (loop [i 0, out (StringBuilder.), in-str? false, esc? false]
      (if (>= i n)
        (str out)
        (let [c (nth line i)]
          (cond
            esc? (recur (inc i) out in-str? false)
            (and in-str? (= c \\)) (recur (inc i) out true true)
            (= c \") (recur (inc i) out (not in-str?) false)
            in-str? (recur (inc i) out true false)
            (and (= c \/) (< (inc i) n) (= \/ (nth line (inc i)))) (str out)
            :else (recur (inc i) (.append out c) false false)))))))

(defn- depth-delta
  "How much `line` changes brace depth."
  [line]
  (let [code (code-of line)]
    (- (count (filter #{\{ \( \[} code))
       (count (filter #{\} \) \]} code)))))

(defn- lead-kind
  "What line `text` is to the item below it, as syn attaches leading text:
     :outer   `///`, `/** .. */` or `#[..]` (attached to the next item)
     :inner   `//!`, `/*! .. */` or `#![..]` (belongs to the enclosing module)
     :comment a plain `//` or `/* .. */` comment (`////` and `/**/` included)
     :blank   whitespace only
     :code    anything else."
  [text]
  (let [t (str/triml text)]
    (cond
      (str/blank? t) :blank
      (str/starts-with? t "//!") :inner
      (and (str/starts-with? t "///") (not (str/starts-with? t "////"))) :outer
      (str/starts-with? t "//") :comment
      (str/starts-with? t "/*!") :inner
      (and (str/starts-with? t "/**")
           (not (str/starts-with? t "/**/"))
           (not (str/starts-with? t "/***"))) :outer
      (str/starts-with? t "/*") :comment
      (str/starts-with? t "#![") :inner
      (str/starts-with? t "#[") :outer
      :else :code)))

(defn- block-depth-delta
  "How much `line` changes block-comment nesting depth (Rust nests `/* */`)."
  [line]
  (- (count (re-seq #"/\*" line)) (count (re-seq #"\*/" line))))

(defn- past
  "0-based index of the line after the construct opening at `i`, whose
   nesting is measured by `delta` and closes when it returns to zero."
  [ls i delta]
  (let [n (count ls)]
    (loop [j i, d 0]
      (if (>= j n)
        n
        (let [d' (+ d (delta (nth ls j)))]
          (if (<= d' 0) (inc j) (recur (inc j) d')))))))

(defn- declaration-line
  "1-based line on which the next declaration at or after 0-based `i`
   begins (its first attached `///`, `/**` or `#[` line, else its first
   code line), skipping blanks, plain comments, inner docs and inner
   attributes. nil when none follows."
  [ls i]
  (let [n (count ls)]
    (loop [i i]
      (when (< i n)
        (let [text (nth ls i)
              t (str/triml text)]
          (case (lead-kind text)
            (:outer :code) (inc i)
            :blank (recur (inc i))
            (:inner :comment)
            (cond
              (str/starts-with? t "/*") (recur (past ls i block-depth-delta))
              (str/starts-with? t "#![") (recur (past ls i depth-delta))
              :else (recur (inc i)))))))))

(defn decl-extent
  "The 1-based inclusive line range of the declaration beginning at `line` in
   `source`, as `{:start-line n :end-line n}`, or a map carrying `:error`.

   A MAP, not a pair: hive-shape's laws read `:start-line` and `:end-line` by
   name and a vector answers them nil, which throws inside the law.

   `line` must be where a declaration BEGINS: its code, or a `///`, `/**` or
   `#[..]` line syn attaches to it. A blank line, a plain comment, an inner
   doc (`//!`, `/*!`) or an inner attribute (`#![..]`) is not attached to the
   next item, so an extent starting there would swallow text that is not the
   declaration's. It is refused with `:extent/not-a-declaration` and, when one
   follows, the `:declaration-line` the caller can retry on.

   Exact over rustfmt-clean source. The declaration ends on the first line at
   which depth has returned to zero and the text ends in `;`, `}` or `,`."
  ([source line] (decl-extent source line nil))
  ([source line _opts]
   (let [ls (lines/split-lines* source)
         n (count ls)]
     (cond
       (or (nil? line) (< line 1) (> line n))
       {:error :extent/out-of-range
        :reason (str "line " line " is outside a source of " n " lines")}

       (not (#{:outer :code} (lead-kind (nth ls (dec line)))))
       (let [decl (declaration-line ls (dec line))]
         (cond-> {:error :extent/not-a-declaration
                  :reason (str "line " line " is a " (name (lead-kind (nth ls (dec line))))
                               " line, which syn does not attach to the next item"
                               (if decl
                                 (str "; the declaration begins on line " decl)
                                 "; no declaration follows it"))}
           decl (assoc :declaration-line decl)))

       :else
       (loop [i (dec line), d 0]
         (if (>= i n)
           {:error :extent/unterminated
            :reason "reached end of source with the declaration still open"}
           (let [text (nth ls i)
                 d' (+ d (depth-delta text))
                 trimmed (str/trimr (code-of text))]
             (if (and (<= d' 0)
                      (or (str/ends-with? trimmed ";")
                          (str/ends-with? trimmed "}")
                          (str/ends-with? trimmed ",")))
               {:start-line line :end-line (inc i)}
               (recur (inc i) d')))))))))

;; =============================================================================
;; Edits
;; =============================================================================

(defn- splice
  "Replace the inclusive range of `extent` in `source` with `text`, or drop it
   when `text` is nil."
  [source {:keys [start-line end-line]} text]
  (lines/splice source start-line end-line text))

(defn- edited
  "Apply `f` to produce candidate source, then hold it to the postcondition.

   Answers `{:source text}` rather than the bare text, so a success and a
   refusal are told apart by SHAPE. The input is checked FIRST and separately,
   so a caller learns which side of the edit was unclean, and which check
   (`:parse` or `:format`) the input failed."
  [source opts f]
  (let [facts (facts-for opts)
        in (verify source opts)]
    (cond
      (not (map? in))
      (let [v (verify (f) (assoc opts :input source))]
        (if (map? v) v {:source v}))

      (:check in)
      {:error (if (= :parse (:check in)) :input-not-parseable :input-not-formatted)
       :reason (str "the source failed the " (name (:check in))
                    " check BEFORE the edit, so no edit was attempted")
       :check (:check in)
       :input-failed? true
       :oracle facts}

      :else
      {:error :rustfmt/no-toolchain
       :reason "rustfmt is not available, so an edit cannot be verified"
       :detail (:reason in)
       :oracle facts})))

(defn replace-decl
  "Replace the declaration at `line` in `source` with `new-text`."
  ([source line new-text] (replace-decl source line new-text nil))
  ([source line new-text opts]
   (let [ext (decl-extent source line)]
     (if (:error ext)
       ext
       (edited source opts #(splice source ext new-text))))))

(defn replace-decl-with
  "Replace the declaration at `line` in `source` with the rendering of `node`."
  [source line node]
  (replace-decl source line (render/render node) nil))

(defn insert-decl-after
  "Insert `new-text` as a declaration following the one at `line`."
  ([source line new-text] (insert-decl-after source line new-text nil))
  ([source line new-text opts]
   (let [ext (decl-extent source line)]
     (if (:error ext)
       ext
       (edited source opts
               #(lines/splice source (inc (:end-line ext)) (:end-line ext)
                              (str "\n" new-text)))))))

(defn delete-decl
  "Remove the declaration beginning at `line`, together with the one blank
   line that separated it from its neighbour."
  ([source line] (delete-decl source line nil))
  ([source line opts]
   (let [ext (decl-extent source line)]
     (if (:error ext)
       ext
       (let [[a b] (lines/with-separator source (:start-line ext) (:end-line ext))]
         (edited source opts
                 #(splice source {:start-line a :end-line b} nil)))))))

;; =============================================================================
;; The module gate
;; =============================================================================

(defn- gate
  "Run one module gate and report it as a named verdict.

   `:gate` is a STRING and `:ok` is unsuffixed, because that is how
   hive-shape's CheckAnswer spells them."
  [id root args]
  (try
    (let [{:keys [exit out err]} (apply sh/sh (concat args [:dir (str root)]))]
      {:gate id
       :ok (zero? exit)
       :output (str/trim (str (or err "") (or out "")))})
    (catch java.io.IOException e
      {:gate id :ok false :output (str (ex-message e))})))

(defn check-module
  "Run cargo's own gates over `root` after `files` changed, and name the gate
   that refused.

   Gates run in cost order and stop at the first refusal: a failed check makes
   every later verdict meaningless rather than merely slower. `:skip-tests?`
   drops the last one. Answers hive-shape's CheckAnswer."
  [root _files opts]
  (let [candidates (cond-> [["fmt" ["cargo" "fmt" "--all" "--check"]]
                            ["check" ["cargo" "check" "--all-targets"]]]
                     (not (:skip-tests? opts)) (conj ["test" ["cargo" "test"]]))]
    (loop [[[id args] & more] candidates, ran []]
      (if (nil? id)
        {:ok true :runs ran}
        (let [v (gate id root args)
              ran' (conj ran v)]
          (if (:ok v)
            (recur more ran')
            {:ok false :runs ran' :failed id}))))))
