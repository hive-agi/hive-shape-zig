;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.rewrite
  "The pattern half of a structural rewrite: a Zig snippet whose placeholder
   identifiers become holes.

   The matching and substitution are hive-shape's (`hive-shape.lang.unify`).
   What lives here is the reading of a snippet into form data with holes.

   WHERE A PLACEHOLDER BINDS, stated because the Go tier's answer is
   undocumented and surprising. There, `__x` binds in EXPRESSION positions
   only: `func __f(__a int)` yields no holes at all, and nothing says so.

   Here a placeholder is any identifier matching `__[a-z][a-z0-9_]*`, and it
   binds in EVERY identifier position the tokenizer reports, including a
   declaration's own name and a parameter's name. That is possible because the
   snippet is read as TOKENS rather than through a typed AST walk, so no
   position is privileged. The cost is the other half of the trade: a
   placeholder cannot stand for a whole statement or a whole block, only for
   an identifier-shaped token. Both limits are real; this one is at least
   uniform.

   `:role` is what the snippet was read as, and it is DERIVED from the snippet
   rather than taken from the caller: a caller who has to say what their
   snippet is has already done the parsing."
  (:require [clojure.string :as str]))

(def placeholder
  "An identifier that is a hole. Two leading underscores, which no Zig
   standard-library name uses and which `zig fmt` leaves alone."
  #"__[a-z][a-z0-9_]*")

(defn holes
  "Every placeholder in `snippet`, as keywords, without the underscores."
  [snippet]
  (into #{} (map #(keyword (subs % 2))) (re-seq placeholder snippet)))

(defn- role-of
  "What `snippet` reads as: a declaration, a statement, or an expression.

   Ordered from most to least specific. A `const`/`fn`/`test` head makes it a
   declaration; a trailing `;` makes it a statement; anything else is an
   expression. This is a syntactic reading and not a parse, which is why a
   snippet that is neither is still given the weakest role rather than
   refused."
  [snippet]
  (let [s (str/trim snippet)]
    (cond
      (re-find #"^(pub\s+)?(const|var|fn|test|export|extern)\b" s) :decl
      (str/ends-with? s ";") :stmt
      :else :expr)))

(defn pattern
  "Read `snippet` as form data with holes, answering a PatternAnswer.

   Blank or unreadable input is refused as a VALUE. A pattern that matches
   everything gates nothing, so an empty snippet is an error and not an
   empty pattern."
  [snippet _opts]
  (cond
    (not (string? snippet))
    {:error :pattern/not-source :reason (str "expected a source string, got " (type snippet))}

    (str/blank? snippet)
    {:error :pattern/blank
     :reason "a blank snippet would match everything, which gates nothing"}

    :else
    (let [h (holes snippet)]
      {:node {:kind :zig/pattern
              :src snippet
              :holes h}
       :role (role-of snippet)
       :holes h})))
