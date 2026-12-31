;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.calc.import-edges
  "A module's `:imports` edges, computed from what each file's header declares
   and what the index reported. Pure: every file is given as data.

   Only a RELATIVE `.zig` path is an edge, and only when it resolves to a
   file the same answer indexed. `std`, a package name from build.zig, and a
   path that climbs out of the root are not guessed at: the edge is dropped,
   because a well-formed edge to the wrong declaration is the worst available
   answer. `:from` is the import binding's own node, so the TCK's
   edge-sources law has a real universe to check; `:to` is the target file's
   module, the namespace half of every id declared in that file."
  (:require [clojure.string :as str])
  (:import [java.nio.file Paths]))

(defn resolve-path
  "`path`, as written in the file at `file` (root-relative), normalised to a
   root-relative path; nil when it is absolute or climbs out of the root."
  [file path]
  (let [dir (or (some-> (re-find #"^(.*)/[^/]*$" (str file)) second) "")
        p (str (.normalize (Paths/get dir (into-array String [(str path)]))))]
    (when-not (or (str/blank? p)
                  (str/starts-with? p "..")
                  (str/starts-with? p "/"))
      p)))

(defn file-module
  "Root-relative file -> the module of the file itself, off the `nodes`
   declared in it: the SHORTEST module any of them carries, because a nested
   container can only extend the file's own. Taking the last node's module
   is the defect the Rust tier's golden crate measured (an inline `mod`)."
  [nodes]
  (reduce (fn [m {:keys [file module]}]
            (update m file (fn [cur] (if (or (nil? cur) (< (count module) (count cur))) module cur))))
          {}
          nodes))

(defn edges
  "IndexEdges for `bindings-by-file` (root-relative file -> that file's
   `import-bindings`) against the `:nodes` of the same answer.

   A file's module is read off the nodes declared in it, so a file with no
   reported declaration is not a target: nothing can be resolved there.
   `:from` is the binding's node AT the file's own module and without a
   parent, so a same-named member of a container cannot stand in for it."
  [{:keys [nodes]} bindings-by-file]
  (let [module-of-file (file-module nodes)
        binding-node (into {} (comp (remove :parent)
                                    (filter #(= (:module %) (module-of-file (:file %))))
                                    (map (fn [n] [[(:file n) (:name n)] (:id n)])))
                           nodes)]
    (into []
          (for [[file bindings] (sort-by key bindings-by-file)
                {:keys [name path line]} bindings
                :when (str/ends-with? (str path) ".zig")
                :let [target (resolve-path file path)
                      to (module-of-file target)
                      from (binding-node [file name])]
                :when (and to from)]
            (cond-> {:from from :to to :rel :imports}
              line (assoc :line line))))))
