;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.pending
  "The one place an unimplemented tier entry is spelled.

   A tier's descriptor must name every entry point it claims BEFORE those
   entries do anything, because `:tier/every-entry-resolves` and
   `:tier/arities-match-the-contract` are measured from the value alone and
   are what force the rest of the library to exist. An entry that is merely
   absent fails those laws silently differently from one that is present and
   honest about being unfinished.

   `unimplemented!` is that honesty: it throws an ex-info a caller can
   discriminate on, rather than an NPE or a wrong answer.")

(defn unimplemented!
  "Throw, naming the entry and the plan stage that lands it.

   Never returns. `stage` is the plan's own W-number, so a caller who hits
   this can find out what it is waiting for."
  [entry stage]
  (throw (ex-info (str entry " is not implemented yet; it lands in " stage)
                  {:error :tier/unimplemented
                   :entry entry
                   :stage stage})))
