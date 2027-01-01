# hive-shape-zig

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape-zig.svg)](https://clojars.org/io.github.hive-agi/hive-shape-zig)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape-zig)](https://cljdoc.org/d/io.github.hive-agi/hive-shape-zig/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape-zig/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape-zig/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

The Zig half of the shape substrate: **Zig-as-data**. A form vocabulary derived
from `std.zig.Ast`, malli value objects for every kind, and a renderer whose
oracle is `zig fmt`.

Leaf lib. Depends *down* on `hive-shape` and never on `hive-carto`, so a cold
clone resolves with no local override. It mounts as the `hive.shape.zig`
IAddon, which registers its tier with `hive-shape.lang.registry`; a consumer
reaches Zig through hive-shape and never by naming this library.

## Install

```clojure
io.github.hive-agi/hive-shape-zig {:mvn/version "0.2.1"}
```

## Namespaces

| ns | what it holds |
|---|---|
| `hive-shape-zig.schema` | the vocabulary: `Node.Tag` -> kind, and a malli value object per kind |
| `hive-shape-zig.render` | node -> Zig source text |
| `hive-shape-zig.parse` | Zig source text -> node. The other direction |
| `hive-shape-zig.edit` | index-addressed declaration edits, `zig fmt` verified |
| `hive-shape-zig.index` | a module's declarations as an IndexAnswer |
| `hive-shape-zig.refs` | every site of one declaration |
| `hive-shape-zig.imports` | the file's `@import` bindings |
| `hive-shape-zig.rewrite` | a snippet read as a pattern with holes |
| `hive-shape-zig.descriptor` | the tier published as an inert VALUE, entry points named as symbols |
| `hive-shape-zig.zig-init` | the `hive.shape.zig` IAddon |

## Three things Zig does differently from Go, all measured

These are not stylistic notes. Each one changed the design.

**`zig fmt` aligns nothing.** gofmt pads a run of consecutive struct fields or
const specs to the run's widest entry plus one, which a per-node renderer
cannot know, which is why `hive-shape-go.render` emits LINES and closes over
the run. `zig fmt` does no such padding, so this renderer is an ordinary
recursive string builder with no run bookkeeping to get wrong. Indentation is
four spaces; there are no tabs.

**Zig has no block comment.** The tokenizer knows `line_comment`,
`doc_comment` and `container_doc_comment` and nothing else, and `zig ast-check`
rejects `/* */`. hive-shape's `LangTier` required a `:block` delimiter pair,
which made a correct Zig tier unrepresentable; the schema was widened upstream
rather than worked around here.

**An id must carry the container chain.** An id is
`<dotted file path>/<container chain>.<name>`. Dropping the chain, as the Go
tier's scheme does, was measured on 1,347 ClojureWasm declarations: 8 ids
collide and 15 declarations become unaddressable. A collision does not lose an
edge, it misdirects one.

## How much of Zig this covers

Two gates over one vocabulary, answering different questions. Rank with the
first, accept with the second, and never report either alone.

The **census** asks whether a kind exists for every `Node.Tag`. It ranks work.
The universe is DERIVED by reflection over the toolchain's own enum, so a new
Zig release shows up as a new uncovered kind rather than as silence.

    dev/zigast/census -vocab               the derived universe
    dev/zigast/census <root>...            the corpus census

    zig 0.16.0                             164 Node.Tags, 44 kinds, 0 unmapped
    ClojureWasm/src                        299 files, 9579 declarations,
                                           0 unparsed, 134 of 164 tags used

A text scrape of `Ast.zig` had said 152 tags. Reflection says 164. That gap is
the argument for deriving rather than parsing, in one number.

The **parse oracle** asks whether the renderer reproduces a declaration's own
bytes. It is strictly stronger and cannot rank anything.

## The render law

    (zig fmt (render form)) = (render form)

Passing it is what licenses rendering WITHOUT shelling out on every call, so
`zig fmt` appears in the test alias and in `edit/verify`, and nowhere on the
render path. `test/hive_shape_zig/render_law_test.clj` discharges it against
hand-CONSTRUCTED nodes rather than parsed ones: a node round-tripped from
source is already formatted and can only confirm the law trivially.

## Two refusals, not one

`edit/verify` distinguishes what the Go tier conflates, and this is the single
thing holding that tier off `:stable`:

    :not-formatted        the EDIT produced unclean output. The edit is wrong.
    :input-not-formatted  the INPUT was already unclean. No edit was tried.

`zig fmt --check` over all of ClojureWasm/src lists nothing, so the second case
does not arise in the target corpus. That is exactly why it has to be
diagnosable rather than assumed away.

## Stated limits

- **`:edges` are `:imports` only.** A file-scope
  `const x = @import("path.zig");` resolves exactly, with no inference, to the
  indexed file at that path, so those edges are minted: `:from` is the
  binding's own node, `:to` is the target file's module. `std`, a package
  name from build.zig, or a path outside the root is dropped, not guessed.
  No `:calls` edge is emitted: Zig has no `go/types`, and resolving a call
  means resolving a name through container scope, `@import` aliases and
  comptime. A resolver that guesses yields a well-formed edge pointing at the
  wrong declaration, which is worse than none. An edge count here says
  nothing about calls.
- **`refs` is lexical.** A site is an identifier token whose text equals the
  declaration's name, so two declarations sharing a bare name share their
  `:use` sites. Exactly one site, the definition, is resolved.
- **Structural promotion is partial.** Every node carries `:src`, its exact
  bytes, so an unmodelled kind still renders and an edit still lands. What an
  unmodelled kind costs is STRUCTURE, never bytes.

## Running it

    clojure -M:test                        the suite
    dev/zigast/census -vocab               regenerate resources/.../node-tags.edn

The `std.zig.Ast` helper (`resources/zigast/ast.zig`) is compiled on first use
into `~/.cache/hive-shape-zig`, keyed by a digest of its source, so editing it
invalidates the cache without anyone remembering to bump anything.

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
