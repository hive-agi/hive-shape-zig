;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.index
  "A whole Zig module's declarations, as hive-shape's IndexAnswer.

   Answers `IndexAnswer | {:error :reason}` and NEVER dies. A helper process
   that segfaults is neither of those, and a consumer cannot tell it apart
   from a module with nothing in it: that happened once, the
   Go tier's indexer crashing mid-scan while the run reported success.

   EDGES ARE `:imports` ONLY, AND THAT IS A STATED LIMIT RATHER THAN A
   MEASUREMENT. A file-scope `const x = @import(\"path.zig\");` resolves
   EXACTLY, with no inference, to the indexed file at that path, so those
   edges are minted (`hive-shape-zig.calc.import-edges`). Zig has no
   `go/types`, so resolving a CALL means resolving a name through container
   scope, `@import` aliases and comptime, and a resolver that guesses produces
   the worst available answer: a well-formed edge pointing at the wrong
   declaration, which every layer downstream then reports success while
   acting on. No `:calls` edge is emitted. A
   consumer must read this docstring, or the maturity note, rather than infer
   from the edge count that the module makes no calls."
  (:require [clojure.java.io :as io]
            [hive-shape-zig.calc.import-edges :as import-edges]
            [hive-shape-zig.imports :as imports]
            [hive-shape-zig.parse.port :as port]
            [hive-shape-zig.parse.zigast :as zigast]))

(def ^:private kind->label
  "The helper's declaration kind -> hive-shape's IndexNode `:label`.

   `:label` IS THE KIND WORD, not a display name. That is the contract the Go
   tier established (`resources/goast/index.go` emits \"Function\", \"Method\",
   \"Type\", \"Variable\", \"Constant\") and the one hive-carto's promoter reads
   through `tier-analyzer/label->kind`: a label outside that map has no kind,
   and `:default-kind nil` makes the promoter DROP the row without a word.

   This tier used to put the declaration's own name here. Every Zig node was
   therefore dropped, every Zig file counted BARREN, and mounting the tier
   FROZE the index it had just claimed - the generic engine leaves a claimed
   extension alone, so nothing wrote Zig rows at all while the scan still
   answered `indexed? true` and `insert-form` still answered `reindexed?
   true`. Measured 2026-09-10 on ClojureWasm: 131 tier nodes, 0 survivors;
   scope-wide 68 of 385 files indexed and 317 barren.

   `field` has no member in the shared vocabulary. A struct field is not an
   addressable declaration, so it is dropped HERE, where the reason is Zig's,
   rather than at a promoter that does not know the language. `const` and
   `var` reach us as one kind, so both are \"Variable\": claiming \"Constant\"
   for a binding we did not measure as constant would be a guess.

   A named `test` block is a \"Function\" carrying `:test true`, the shape the
   Go tier gives a test function."
  {"fn"   "Function"
   "test" "Function"
   "var"  "Variable"})

(defn- node-of
  "One helper declaration -> an IndexNode, or nil when its Zig kind has no
   member in hive-shape's shared label vocabulary."
  [d]
  (when-let [label (kind->label (:kind d))]
    (cond-> {:id (:id d)
             :label label
             :name (:name d)
             :module (:module d)
             :file (:file d)
             :line (:line d)
             :end-line (:end-line d)
             :exported (boolean (:exported d))
             :test (boolean (:test d))}
      (seq (:container d)) (assoc :parent (:container d)))))

(defn- package-of
  "One helper file entry -> an IndexPackage.

   A Zig file IS a container, so the compilation unit and the namespace are
   the same thing and `:files` is always 1. `:errors` is omitted rather than
   sent empty, because an empty vector would claim a check that did not run."
  [p files-with-errors]
  (let [errs (get files-with-errors (:file p))]
    (cond-> {:module (:name p)
             :dir (or (some-> (:file p) (clojure.string/replace #"/[^/]*$" "")) "")
             :name (:name p)
             :files 1
             :test-files 0}
      (seq errs) (assoc :errors (vec errs)))))

(defn- bindings-by-file
  "Root-relative file -> that file's `import-bindings`, for every file the
   helper reported. A file that cannot be read contributes nothing: the edge
   is dropped rather than guessed."
  [root files]
  (into {}
        (keep (fn [f]
                (try [f (imports/import-bindings (slurp (io/file (str root) f)))]
                     (catch Exception _ nil))))
        files))

(defn index-module
  "Index `root`. With `{:probe? true}` answers `{:available? bool}` without
   indexing anything.

   `:nodes` is a KEEP, not a map: a declaration whose Zig kind has no member
   in hive-shape's shared label vocabulary is dropped here, and `:stats`
   counts what survived rather than what the helper offered. `:edges` are the
   `:imports` edges the file headers resolve to, and nothing else."
  [root opts]
  (if (:probe? opts)
    {:available? (port/available? zigast/host)}
    (let [raw (zigast/index-module root)]
      (if (:error raw)
        raw
        (let [nodes (into [] (keep node-of) (:nodes raw))
              edges (import-edges/edges {:nodes nodes}
                                        (bindings-by-file root (map :file (:packages raw))))
              errs (:errors raw)
              by-file (reduce (fn [m e] (update m (:file e) (fnil conj []) (:reason e)))
                              {} errs)]
          {:root (str root)
           :language :zig
           :packages (mapv #(package-of % by-file) (:packages raw))
           :nodes nodes
           :edges edges
           :errors (mapv #(str (:file %) ": " (:reason %)) errs)
           :stats {:nodes (count nodes)
                   :packages (count (:packages raw))
                   :edges (count edges)
                   :errors (count errs)}})))))
