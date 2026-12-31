;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.refs
  "Every site of one indexed declaration, as hive-shape's RefsAnswer.

   Sites are the identifier's own coordinates, `[col, end-col)` on a 1-based
   line, which is what makes a rename a splice rather than a search. Exactly
   one site is `:def`, the declaration's own name token.

   RESOLUTION IS LEXICAL, and that is a stated limit. A site is an identifier
   token whose text equals the declaration's name. Two declarations sharing a
   bare name across containers therefore share their `:use` sites, and a
   caller that renames from this answer would touch both. What the answer will
   never do is point at the WRONG declaration and claim precision: the sites
   are reported as what they are, name matches, and the definition among them
   is the only one that is resolved."
  (:require [hive-shape-zig.parse.zigast :as zigast]))

(defn refs
  "Every site of `id` under `root`, addressed by the id `index-module` minted."
  [root id _opts]
  (let [raw (zigast/refs-of root id)]
    (if (:error raw)
      raw
      (let [nm (or (:name raw)
                   (-> (str id) (clojure.string/split #"/") last
                       (clojure.string/split #"\.") last))]
        {:root (str root)
         :id (str id)
         :name nm
         :sites (mapv (fn [s]
                        {:file (:file s)
                         :line (:line s)
                         :col (:col s)
                         :end-col (:end-col s)
                         :kind (:kind s)
                         :text nm})
                      (:sites raw))
         :errors (vec (:errors raw))}))))
