;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.parse
  "Zig source text -> node. The inverse of `hive-shape-zig.render`.

   Answers only where the `std.zig.Ast` helper can be compiled. That is a
   runtime condition, not a capability claim: the descriptor names this entry
   unconditionally and `available?` is the probe."
  (:require [hive-shape-zig.parse.port :as port]
            [hive-shape-zig.parse.zigast :as zigast]
            [hive-shape-zig.schema :as schema]))

(defn available?
  "True iff a Zig AST can be read right now. Never throws."
  ([] (available? zigast/host))
  ([host] (port/available? host)))

(defn- promote-decl
  "One helper declaration -> a node.

   `:src` is the declaration's exact bytes, so the node renders back to what
   it came from whether or not its kind is modelled structurally.
   `:structured?` is false until a promoter for that kind exists, and it is
   the number the parse probe reports separately from round-trip: a tier can
   be byte-faithful and structurally empty at the same time, and reporting
   only the first would be a lie by omission."
  [d]
  (let [kind (or (schema/tag->kind (:tag d)) :zig/unknown)]
    (cond-> {:kind kind
             :src (:src d)
             :tag (:tag d)}
      (:name d) (assoc :name (:name d))
      (:container d) (assoc :container (:container d))
      (:line d) (assoc :line (:line d) :end-line (:end-line d))
      false (assoc :structured? true))))

(defn parse
  "Zig source -> the node, or a map carrying `:error`.

   A parse failure is a VALUE. Bad input is the normal case for a parser and
   is not exceptional here."
  ([source] (parse source nil))
  ([source _opts]
   (let [a (port/ast-of zigast/host source)]
     (if (:error a)
       a
       {:kind :zig/file
        :src (:src a)
        :decls (mapv promote-decl (:decls a))}))))

(defn parse-module
  "Probe or index a module root.

   With `{:probe? true}` answers `{:available? bool}` WITHOUT parsing, which
   is what lets a consumer decide whether to offer the tier at all without
   paying for a scan."
  [root opts]
  (if (:probe? opts)
    {:available? (available?)}
    (zigast/index-module root)))
