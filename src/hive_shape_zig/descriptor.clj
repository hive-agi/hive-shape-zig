;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.descriptor
  "What hive-shape-zig can do for Zig, published as a VALUE.

   Requires no other namespace of this library, registers nothing, calls
   nothing at load. Reading it costs a var deref.

   Entry points are SYMBOLS, not vars: a var would load the namespace it
   points at. The consumer resolves them itself, at call time."
  (:require [hive-shape.lang.schema :as ls]))

(def descriptor
  "hive-shape-zig's tier, as data.

   `:formatter` names `zig fmt` as an ORACLE, not a dependency: it is the
   command `:verify` shells to, and the render law
   `(zig fmt (render f)) = (render f)` is what licenses rendering without it.
   `zig fmt` accepts no layout option, so the oracle is a function of the
   source alone.

   `:extent` is exact only over `zig fmt`-clean source, the precondition
   `:verify` keeps. A consumer holding an indexed end line should prefer it.

   `:parse` is the inverse of `:render`, and it is CONDITIONAL: it answers
   only where the `std.zig.Ast` helper can be compiled. The entry point is
   named unconditionally because a descriptor states a capability, not a
   machine's current ability to exercise it; `hive-shape-zig.parse.port` is
   the runtime probe.

   `:index` walks a module's declarations and relations and answers them as
   hive-shape's IndexAnswer. Same helper, same condition, same probe:
   `(index-module root {:probe? true})`.

   `:refs` answers every SITE of one indexed declaration, addressed by the id
   `:index` minted for it, as hive-shape's RefsAnswer. Sites are byte ranges,
   not name matches, which is what a rename is planned from.

   `:check` runs Zig's own module gate after an edit landed and names the gate
   that refused.

   `:pattern` reads a Zig snippet whose placeholder identifiers are holes, the
   pattern half of a structural rewrite; the matching is hive-shape's.

   `:imports` edits the file's dependency declarations. Zig has no import
   STATEMENT: a dependency is a top-level `const name = @import(\"path\");`, so
   these are declarations that happen to be addressable by qn as well. The
   entry exists anyway because WHERE such a binding belongs, and what the
   formatter does with its neighbours, is the language's business rather than
   a caller's string surgery.

   `:evidence` states what a declaration's TYPES and BODY are: `:contract`
   answers its own signature as ONE malli function schema, `:lower` answers
   its body in hive-shape's Clojure-shaped kernel surface. Both read the
   declaration's `:src` text and neither judges provability;
   `hive-shape.lang.evidence` derives `provable?` and `lift` from the pair."
  {:language   :zig
   :extensions #{"zig"}
   :comment    {:line "//"}
   :render     {:file 'hive-shape-zig.render/render-file
                :node 'hive-shape-zig.render/render}
   :extent     'hive-shape-zig.edit/decl-extent
   :edit       {:replace-decl      'hive-shape-zig.edit/replace-decl
                :replace-decl-with 'hive-shape-zig.edit/replace-decl-with
                :insert-decl-after 'hive-shape-zig.edit/insert-decl-after
                :delete-decl       'hive-shape-zig.edit/delete-decl}
   :verify     'hive-shape-zig.edit/verify
   :validate   'hive-shape-zig.schema/node?
   :formatter  {:command "zig" :role :oracle}
   :parse      'hive-shape-zig.parse/parse
   :index      'hive-shape-zig.index/index-module
   :refs       'hive-shape-zig.refs/refs
   :check      'hive-shape-zig.edit/check-module
   :pattern    'hive-shape-zig.rewrite/pattern
   :imports    'hive-shape-zig.imports/edit-imports
   :evidence   {:contract 'hive-shape-zig.evidence/contract
                :lower    'hive-shape-zig.evidence/lower}})

(defn valid-descriptor?
  "True iff `d` conforms to hive-shape's LangTier.

   The schema is hive-shape's, not this library's: a tier that carried its own
   copy could drift from the registry that admits it."
  [d]
  (ls/valid-tier? d))

(defn entry-symbols
  "Every symbol `d` names, in one flat vector. Pure.

   Delegates to hive-shape.lang.schema/entry-symbols, so an entry point added
   to LangTier is enumerated here without editing this fn."
  [d]
  (ls/entry-symbols d))
