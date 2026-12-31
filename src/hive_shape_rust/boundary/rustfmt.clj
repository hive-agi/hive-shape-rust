;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-rust.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-rust.boundary.rustfmt
  "`IFormatter` over the real `rustfmt`. The ONLY namespace that spells the
   command.

   Formatting happens in a temp directory carrying a COPY of the project's
   rustfmt.toml, so the oracle matches the project's without this library ever
   writing inside the user's crate. `--config-path` cannot do this job: aimed
   at a directory holding no rustfmt.toml it is a hard error, not a fallback."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-rust.port :as port]
            [hive-shape.lang.toolchain :as toolchain])
  (:import [java.nio.file Files Path Paths]
           [java.nio.file.attribute FileAttribute]))

(def ^:const command "rustfmt")

(def ^:const tool :rustfmt)

(def ^:const env-var
  "Honoured below config.edn. A machine may set it; an operator configures it."
  "HIVE_SHAPE_RUSTFMT")

(defn- rustfmt-candidates
  "Where a rustup or cargo install puts rustfmt."
  []
  (let [home (System/getProperty "user.home")
        cargo (or (not-empty (System/getenv "CARGO_HOME"))
                  (str home "/.cargo"))]
    [(str cargo "/bin/rustfmt")
     (str home "/.local/share/cargo/bin/rustfmt")
     (str home "/.rustup/toolchains/stable-x86_64-unknown-linux-gnu/bin/rustfmt")
     (str home "/.local/bin/rustfmt")]))

(defn derive-rustfmt
  "Find rustfmt without being told. nil when it is genuinely absent.

   rustup installs into CARGO_HOME/bin, which is on PATH for an interactive
   shell and frequently is not for a daemon."
  []
  (toolchain/first-executable (rustfmt-candidates)))

(toolchain/register-deriver! tool derive-rustfmt)

(defn resolution
  "Which rung decided, and what it chose: `{:binary :source :executable?}`."
  []
  (toolchain/resolve-binary tool {:env env-var :default command}))

(defn persist!
  "Record a DERIVED rustfmt path in config.edn."
  []
  (toolchain/persist! tool {:env env-var :default command}))

(defn resolved-command
  "The rustfmt executable to run."
  []
  (:binary (resolution)))

(defn available?
  "True iff rustfmt can run right now. Never throws."
  []
  (try (zero? (:exit (sh/sh (resolved-command) "--version")))
       (catch java.io.IOException _ false)
       (catch Exception _ false)))

(defn- scratch-dir
  "A fresh temp directory carrying a COPY of the rustfmt.toml `facts` names.

   A temp directory has nothing above it, so the copy is the whole oracle."
  ^Path [facts]
  (let [d (Files/createTempDirectory "hive-shape-rust-fmt" (make-array FileAttribute 0))]
    (when-let [cfg (:config-path facts)]
      (let [src (io/file cfg)]
        (when (.isFile src)
          (io/copy src (.toFile (.resolve d "rustfmt.toml"))))))
    d))

(defn format-source
  "`source` under `facts` -> `{:source formatted}`, or `{:error ...}`.

   The source goes in on STDIN, with the scratch directory as the working
   directory. rustfmt then finds the copied rustfmt.toml (so its
   `style_edition` and other options apply) and, unlike a file argument, does
   not try to resolve out-of-line `mod x;` declarations, which a lone file in
   a temp dir cannot satisfy.

   A rustfmt that REFUSES the source (a parse error, or an edition that does
   not accept it) is `{:error :rustfmt/refused}`, distinct from rustfmt being
   absent or broken. When it cannot run at all, `toolchain/unrunnable` says
   which: an absent binary names the RESOLUTION rung and the config key, a
   host that cannot spawn says so instead of sending the reader to config.edn."
  [source facts]
  (let [r (resolution)]
    (if-not (available?)
      (toolchain/unrunnable tool r)
      (let [dir (scratch-dir facts)]
        (try
          (let [{:keys [exit out err]}
                (sh/sh (resolved-command) "--edition" (:edition facts)
                       "--emit" "stdout"
                       :in source :dir (str dir))]
            (cond
              (not (zero? exit))
              {:error :rustfmt/refused
               :reason (str/trim (or (not-empty err) (str "rustfmt exited " exit)))}

              :else {:source out}))
          (catch Exception e
            {:error :rustfmt/failed :reason (ex-message e)})
          (finally
            (try (Files/deleteIfExists (.resolve dir "rustfmt.toml"))
                 (Files/deleteIfExists dir)
                 (catch Exception _cleanup-is-best-effort nil))))))))

(defrecord RustfmtOracle []
  port/IFormatter
  (formatter-available? [_] (available?))
  (format-source [_ source facts] (format-source source facts)))

(def oracle
  "The default oracle. A value, so a caller can substitute another."
  (->RustfmtOracle))

(defn identity-oracle
  "An `IFormatter` that answers its input unchanged.

   For tests of everything ABOVE the oracle: with it, every well-formed
   render is clean by construction, so a failure is the tier's and not
   rustfmt's."
  []
  (reify port/IFormatter
    (formatter-available? [_] true)
    (format-source [_ source _] {:source source})))
