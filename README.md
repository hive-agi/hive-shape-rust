# hive-shape-rust

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape-rust.svg)](https://clojars.org/io.github.hive-agi/hive-shape-rust)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape-rust)](https://cljdoc.org/d/io.github.hive-agi/hive-shape-rust/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape-rust/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape-rust/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

The **Rust language tier** for [hive-shape](https://github.com/hive-agi/hive-shape): a form vocabulary
derived from `syn`'s own type definitions, malli value objects, and a renderer
verified against `rustfmt` as an oracle.

Registers into hive-shape's tier registry as the `hive.shape.rust` addon. A
consumer reaches Rust through hive-shape, never by naming this library.

    hive.shape.rust  ->  hive.shape  ->  hive.carto

## Install

```clojure
io.github.hive-agi/hive-shape-rust {:mvn/version "0.2.1"}
```

## What it does

| entry | answers |
|---|---|
| `render` / `render-file` | node -> Rust source |
| `parse` | Rust source -> node, byte-faithful |
| `extent` | a declaration's `{:start-line :end-line}` |
| `edit/*` | replace, replace-with, insert-after, delete, each `{:source ...}` |
| `verify` | the source, or a refusal naming the oracle it measured under |
| `imports` | `use` declarations, inserted in sorted position |
| `index` | a crate's declarations; `:edges` are `mod <name>;` -> file only (stated limit: no `use`, no calls) |
| `refs` | every lexical site of one declaration, one resolved `:def` |
| `check` | `cargo fmt --check`, `cargo check`, `cargo test`, in cost order |
| `pattern` | a snippet with `__holes`, for structural rewrite |

## The oracle is config-relative

`rustfmt` is **not** a function of the source alone. It reads the nearest
`rustfmt.toml` up the directory tree and obeys `--edition`, and edition 2015
refuses source 2018 accepts. So the render law

    (fmt (render f)) = (render f)

holds only relative to a config, and every `verify` answer carries the
`ProjectFacts` it measured under: edition, config path, crate root, workspace
root. An answer that does not name its oracle cannot be checked by whoever
reads it later.

This is the one place the Rust tier and the Zig tier genuinely differ in
shape, and it is why there are three ports here rather than one.

## Layout

    src/hive_shape_rust/
      port.clj              IAstSource | IFormatter | IProjectFacts
      schema.clj            the domain, as malli value objects
      vocab.clj             the derived node universe, as a value
      calc/                 pure: lines, ids, cargo
      policy/               decisions: kind, oracle
      boundary/             I/O: rustast, rustfmt, project
      render|parse|edit|imports|index|refs|rewrite.clj
      descriptor.clj        the tier, as data
      rust_init.clj         the IAddon adapter

Strictly downward: `boundary` may call `policy` and `calc`, `calc` calls
nothing of this library but itself. Nothing above `boundary` names a
subprocess.

## The vocabulary is derived, never written

`resources/hive_shape_rust/node-tags.edn` is generated from syn's own
`src/gen/visit.rs`, which is codegen output carrying one match arm per variant
of every syntax tree enum. 33 enums, 210 variants, of which 31 are
declaration-level. Regenerate with:

    resources/rustast/target/release/rustast -vocab > resources/hive_shape_rust/node-tags.edn

`policy.kind/unmapped` is the gate on that universe and a test asserts it is
empty, which is a real assertion rather than a vacuous one precisely because
the universe comes from syn and not from the keys of the map it checks.

## Testing

    clojure -M:test

45 tests / 135 assertions. Golden + property + mutation (`hive-test`
`deftrifecta`) over the pure calculation layer, the render law against both a
substituted oracle and the real `rustfmt`, and hive-shape's 29-law TCK at all
three rungs.

Tests marked `^:toolchain` shell out; they report as passing-unmeasured when
`rustfmt` or `cargo` is absent, because a missing toolchain is not a failing
tier.

## Measured against real Rust

`~/PP/clojurust/crates`, 331 files, 8619 declarations:

    SRC FIDELITY   100.00%   331/331 files carry their own bytes
    ROUND TRIP     100.00%   331/331 files survive render . parse
    KIND KNOWN     100.00%   8619/8619 declarations map to a kind
    STRUCTURED       0.00%   0/8619 declarations are form data

STRUCTURED is the number to raise, and it is reported separately on purpose.
An edit never loses bytes; that is not the same as a rewrite being able to
address a declaration's parts.

## Development

`deps.edn` carries `:mvn/version` coordinates only, so a cold clone resolves
identically. Personal `:local/root` overrides live in an untracked
`local.deps.edn`:

    clojure -Sdeps "$(cat local.deps.edn)" -M:test

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
