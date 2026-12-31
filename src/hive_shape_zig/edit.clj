;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.edit
  "Index-addressed declaration edits over Zig source, `zig fmt` verified.

   `decl-extent` resolves a declaration's end from its start line by tracking
   brace depth. That is exact rather than heuristic ONLY because the source is
   `zig fmt`-clean, and a precondition the tool itself can break is a
   precondition that will be broken. So `verify` re-checks it on the OUTPUT:
   an edit whose result `zig fmt` would reformat is REFUSED, not written.

   TWO REFUSALS, NOT ONE. hive-shape-go answers `:not-formatted` both when an
   edit produced unclean output and when the INPUT was already unclean, and
   that conflation is the single thing holding that tier off `:stable`, because
   the tier's correct refusal reads as a renderer bug to every consumer. Here
   they are different values from the first commit:

       :not-formatted        the EDIT produced unclean output. The edit is wrong.
       :input-not-formatted  the INPUT was already unclean. No edit was tried.

   Measured 2026-09-07: `zig fmt --check` over all of ClojureWasm/src lists
   nothing, so the second case does not arise in the target corpus. That is
   precisely why it has to be diagnosable rather than assumed away."
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-zig.calc.lines :as lines]
            [hive-shape-zig.render :as render]
            [hive-shape-zig.zigcmd :as zigcmd]
            [hive-shape.lang.toolchain :as toolchain]))

;; =============================================================================
;; The oracle
;; =============================================================================

(defn- zig-fmt
  "`zig fmt` over `source`: `{:ok text}`, or `{:error ...}`.

   The executable comes from `zigcmd`, so the operator's answer in config.edn
   is honoured. When the spawn itself throws, `toolchain/unrunnable` says
   WHICH failure it was: an absent binary (a config answer) or a host that can
   no longer spawn anything (a restart answer); the two used to share one
   sentence that sent the reader to config.edn either way."
  [source]
  (let [r (zigcmd/resolution)]
    (try
      (let [{:keys [exit out err]} (sh/sh (:binary r) "fmt" "--stdin" :in source)]
        (if (zero? exit)
          {:ok out}
          {:error :zig/unparsable
           :reason (str/trim (or err "zig fmt refused the source"))}))
      (catch java.io.IOException _
        (toolchain/unrunnable zigcmd/tool r)))))

(defn formatted?
  "True iff `zig fmt` would leave `source` alone. nil when it could not look."
  [source]
  (let [a (zig-fmt source)]
    (when-not (:error a) (= source (:ok a)))))

(defn verify
  "Source -> the source, or a map carrying `:error`.

   The tier's `:verify` entry, and the postcondition every edit re-asserts."
  [source]
  (let [a (zig-fmt source)]
    (cond
      (:error a) a
      (= source (:ok a)) source
      :else {:error :not-formatted
             :reason "zig fmt would reformat this source"
             :formatted (:ok a)})))

;; =============================================================================
;; Extent
;; =============================================================================

(defn decl-extent
  "The 1-based inclusive line range of the declaration beginning at `line` in
   `source`, as `{:start-line n :end-line n}`, or a map carrying `:error`.

   A MAP, not a pair. hive-shape's laws read `:start-line` and `:end-line` by
   name, and a vector answers them nil, which is an NPE inside the law rather
   than a failure the law can report.

   Exact over `zig fmt`-clean source. The arithmetic is
   `calc.lines/declaration-end`; what stays here is the ERROR vocabulary,
   which is this entry's contract rather than a calculation."
  ([source line] (decl-extent source line nil))
  ([source line _opts]
   (let [n (lines/line-count source)]
     (if (or (nil? line) (< line 1) (> line n))
       {:error :extent/out-of-range
        :reason (str "line " line " is outside a source of " n " lines")}
       (if-let [end (lines/declaration-end source line)]
         {:start-line line :end-line end}
         {:error :extent/unterminated
          :reason "reached end of source with the declaration still open"})))))

;; =============================================================================
;; Edits
;; =============================================================================

(defn- splice
  "Replace the inclusive line range of `extent` in `source` with `text`, or
   drop it when `text` is nil."
  [source {:keys [start-line end-line]} text]
  (lines/splice source start-line end-line text))

(defn- edited
  "Apply `f` to produce candidate source, then hold it to the postcondition.

   Answers `{:source text}` rather than the bare text. That is hive-shape's
   convention for an edit entry, and the reason is the same one that makes a
   refusal a map: a success and a failure must be told apart by SHAPE, and a
   bare string that happens to contain the word error is not distinguishable
   from anything.

   The input is checked FIRST and separately, so a caller is told which side
   of the edit was unclean."
  [source f]
  (let [in (formatted? source)]
    (cond
      (nil? in) {:error :zig/no-toolchain
                 :reason "zig is not on PATH, so an edit cannot be verified"}
      (false? in) {:error :input-not-formatted
                   :reason "the source was not zig fmt-clean BEFORE the edit, so no edit was attempted"}
      :else
      (let [candidate (f)
            v (verify candidate)]
        (if (:error v) v {:source candidate})))))

(defn replace-decl
  "Replace the declaration at `line` in `source` with `new-text`."
  ([source line new-text] (replace-decl source line new-text nil))
  ([source line new-text _opts]
   (let [ext (decl-extent source line)]
     (if (:error ext)
       ext
       (edited source #(splice source ext new-text))))))

(defn replace-decl-with
  "Replace the declaration at `line` in `source` with the rendering of `node`."
  [source line node]
  (replace-decl source line (render/render node) nil))

(defn insert-decl-after
  "Insert `new-text` as a declaration following the one at `line`."
  ([source line new-text] (insert-decl-after source line new-text nil))
  ([source line new-text _opts]
   (let [ext (decl-extent source line)]
     (if (:error ext)
       ext
       (edited source
               #(lines/splice source (inc (:end-line ext)) (:end-line ext)
                              (str (apply str (repeat lines/separator-lines "\n"))
                                   new-text)))))))

(defn- with-separator
  "Widen `extent` over ONE adjacent blank line, following by preference.

   A declaration at file scope owns the blank line that separates it from its
   neighbour. Removing the declaration alone leaves two consecutive blanks,
   which `zig fmt` collapses, so `verify` refuses the tier's own delete: the
   edit is correct and the output is still not formatted. Taking the separator
   with the declaration is what makes delete idempotent under the oracle."
  [source {:keys [start-line end-line]}]
  (let [[a b] (lines/with-separator source start-line end-line)]
    {:start-line a :end-line b}))

(defn delete-decl
  "Remove the declaration beginning at `line` from `source`, together with the
   one blank line that separated it from its neighbour."
  ([source line] (delete-decl source line nil))
  ([source line _opts]
   (let [ext (decl-extent source line)]
     (if (:error ext)
       ext
       (edited source #(splice source (with-separator source ext) nil))))))

;; =============================================================================
;; The module gate
;; =============================================================================

(defn- gate
  "Run one module gate and report it as a named verdict.

   `:gate` is a STRING and `:ok` is unsuffixed, because that is how
   hive-shape's CheckAnswer spells them. The tier answers the consumer's
   vocabulary, not its own."
  [id root args]
  (try
    (let [{:keys [exit out err]} (apply sh/sh (concat args [:dir (str root)]))]
      {:gate id
       :ok (zero? exit)
       :output (str/trim (str (or err "") (or out "")))})
    (catch java.io.IOException e
      {:gate id :ok false :output (str (ex-message e))})))

(defn check-module
  "Run Zig's own module gate over `root` after `files` changed, and name the
   gate that refused.

   The gates run in cost order and stop at the first refusal, because a build
   failure makes every later verdict meaningless rather than merely slower.
   `:skip-tests?` drops the last one. Answers hive-shape's CheckAnswer.

   Every gate runs the RESOLVED zig, so a gate and the oracle cannot end up
   disagreeing about which toolchain they measured."
  [root _files opts]
  (let [zig (zigcmd/command)
        candidates (cond-> [["fmt" [zig "fmt" "--check" "."]]
                            ["ast-check" [zig "fmt" "--ast-check" "--check" "."]]
                            ["build" [zig "build"]]]
                     (not (:skip-tests? opts)) (conj ["test" [zig "build" "test"]]))]
    (loop [[[id args] & more] candidates, ran []]
      (if (nil? id)
        {:ok true :runs ran}
        (let [v (gate id root args)
              ran' (conj ran v)]
          (if (:ok v)
            (recur more ran')
            {:ok false :runs ran' :failed id}))))))
