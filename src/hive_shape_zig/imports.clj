;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.imports
  "The file's dependency declarations.

   Zig has no import STATEMENT. A dependency is a top-level
   `const name = @import(\"path\");`, so these are ordinary declarations that
   also happen to be the file's header. The entry exists anyway because where
   such a binding belongs, and what the formatter does with its neighbours, is
   the language's business rather than a caller's string surgery.

   TWO CONSEQUENCES OF THAT, WORTH STATING BECAUSE THEY DIFFER FROM GO.

   An unused Go import FAILS THE BUILD, so a rewrite that orphans one is not
   finished until the header follows. An unused Zig `const` binding is also an
   error, so the obligation carries over unchanged; what does not carry over
   is the ordering rule. gofmt sorts an import block; `zig fmt` leaves these
   declarations exactly where they are, because to it they are not a block at
   all. So a path is added AFTER the last existing binding rather than into
   sorted position: sorting them would be this library inventing a convention
   the language does not have.

   `:remove` runs before `:add`, and neither a missing removal nor a duplicate
   addition is an error: a caller asking for an absent import to be gone
   already has what it wants."
  (:require [clojure.string :as str]
            [hive-shape.lang.schema :as ls]))

(def ^:private import-line
  "A top-level `const <name> = @import(\"<path>\");`, captured.

   Anchored at column zero: a binding nested inside a container is that
   container's business and not the file's header."
  #"(?m)^const\s+([A-Za-z_][A-Za-z0-9_]*)\s*=\s*@import\(\"([^\"]+)\"\)\s*;\s*$")

(defn import-bindings
  "Every file-scope `const <name> = @import(\"<path>\");` in `source`, in
   source order, as `{:name :path :line}` with a 1-based line.

   The one reading of the header; `imported` and the index's `:imports`
   edges are both projections of it."
  [source]
  (let [m (re-matcher import-line (str source))]
    (loop [acc []]
      (if (.find m)
        (recur (conj acc {:name (.group m 1)
                          :path (.group m 2)
                          :line (inc (count (filter #{\newline}
                                                    (subs (str source) 0 (.start m)))))}))
        acc))))

(defn imported
  "Every dependency path `source` declares at file scope, in source order."
  [source]
  (mapv :path (import-bindings source)))

(defn- binding-name
  "The identifier a path is conventionally bound to.

   `std` -> std, `foo/bar.zig` -> bar. A name that would not be a legal Zig
   identifier is sanitised rather than rejected, because the caller asked for
   a dependency and not for a name."
  [path]
  (let [base (-> path (str/split #"/") last (str/replace #"\.zig$" ""))
        cleaned (str/replace base #"[^A-Za-z0-9_]" "_")]
    (if (re-matches #"^[A-Za-z_].*" cleaned) cleaned (str "_" cleaned))))

(defn- drop-paths
  "Remove the file-scope import bindings naming any path in `paths`."
  [source paths]
  (let [gone (set paths)]
    (if (empty? gone)
      source
      (->> (str/split source #"\n" -1)
           (remove (fn [line]
                     (when-let [[_ _ path] (re-matches
                                            #"^const\s+[A-Za-z_][A-Za-z0-9_]*\s*=\s*@import\(\"([^\"]+)\"\)\s*;\s*$"
                                            line)]
                       (gone path))))
           (str/join "\n")))))

(defn- add-paths
  "Introduce a binding for each path not already declared, after the last
   existing import binding, or at the top of the file when there is none."
  [source paths]
  (let [have (set (imported source))
        wanted (remove have (distinct paths))]
    (if (empty? wanted)
      source
      (let [ls* (vec (str/split source #"\n" -1))
            new-lines (mapv #(format "const %s = @import(\"%s\");" (binding-name %) %) wanted)
            last-import (last (keep-indexed
                               (fn [i l]
                                 (when (re-matches
                                        #"^const\s+[A-Za-z_][A-Za-z0-9_]*\s*=\s*@import\(\"[^\"]+\"\)\s*;\s*$"
                                        l)
                                   i))
                               ls*))
            at (if last-import (inc last-import) 0)]
        (str/join "\n" (concat (subvec ls* 0 at) new-lines (subvec ls* at)))))))

(defn edit-imports
  "Apply `ops` to `source`'s dependency declarations.

   `ops` is an ImportOps: `:remove` before `:add`, both optional, `{}` the
   identity. Anything else is REFUSED by name rather than half-applied, and
   the schema doing the refusing is hive-shape's, so this tier cannot drift
   from what the registry admits.

   Answers `{:ok source}`. Note that an edit entry answers `{:source ...}` and
   this one answers `{:ok ...}`: the two spellings are hive-shape's, not a
   choice made here, and a tier that harmonised them would fail the laws that
   read them."
  [source ops]
  (if-not (ls/valid-import-ops? ops)
    {:error :imports/not-import-ops
     :reason (str "not an ImportOps: " (pr-str ops))}
    {:ok (-> source
             (drop-paths (:remove ops))
             (add-paths (:add ops)))}))
