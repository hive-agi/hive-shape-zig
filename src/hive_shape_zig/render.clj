;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.render
  "Node -> Zig source text.

   The oracle is `zig fmt`, and the law it discharges is

       (zig fmt (render form)) = (render form)

   Passing that law is what licenses rendering WITHOUT shelling out on every
   call, so `zig fmt` is absent from this namespace: it belongs to the test
   alias and to `hive-shape-zig.edit/verify`.

   LAYOUT, measured 2026-09-07 against zig 0.16.0 with `zig fmt --stdin | cat -A`,
   not recalled:

       indentation     FOUR SPACES per depth. No tabs anywhere.
       alignment       NONE. Consecutive struct fields, enum members and
                       const declarations are NOT padded to a common column.
       multiline str   the `\\\\` lines are indented one level; the closing
                       `;` sits at column zero.
       empty body      `pub fn f() void {}` stays on one line.

   That second row is the whole architectural difference from the Go tier.
   gofmt aligns a RUN of consecutive fields to the run's widest entry plus
   one, which a per-node renderer cannot know, which is why
   `hive-shape-go.render` emits LINES and closes over the run. `zig fmt`
   aligns nothing, so this renderer is an ordinary recursive string builder
   and no run bookkeeping exists to get wrong.

   `:src` IS A FIRST-CLASS ANSWER. A node the vocabulary does not model
   structurally still renders, from the exact bytes it was parsed from. That
   is what makes the tier useful before the vocabulary is complete, and what
   makes the round-trip law hold while the STRUCTURED ratio is still climbing.
   The two numbers measure different things and the probe reports both."
  (:require [clojure.string :as str]))

(def indent-unit
  "One level of indentation. Measured, not chosen."
  "    ")

(defn- ind [depth] (str/join (repeat depth indent-unit)))

(declare render*)

(defn- render-seq
  "Render `nodes` at `depth`, joined by `sep`."
  [nodes depth sep]
  (str/join sep (map #(render* % depth) nodes)))

(defn- block-body
  "Statement lines of a block, each on its own line at depth+1, or \"\" when
   the block is empty. Empty renders as `{}` at the call site."
  [stmts depth]
  (when (seq stmts)
    (str/join "\n" (map (fn [s] (str (ind (inc depth)) (render* s (inc depth)) ";")) stmts))))

(defn- params
  "A parameter list. Zig writes `name: Type`, and an unnamed parameter is
   just the type."
  [ps depth]
  (str/join ", "
            (map (fn [p]
                   (if-let [n (:name p)]
                     (str n ": " (render* (:type p) depth))
                     (render* (:type p) depth)))
                 ps)))

(defmulti render-kind
  "Render one node of a modelled kind. Dispatches on `:kind`.

   An OPEN set: a kind this tier grows later registers here without editing a
   case ladder. `:default` is the `:src` fallback rather than an error,
   because a node whose kind is unmodelled is a stated tier limit and not a
   failure to report."
  (fn [node _depth] (:kind node)))

(defmethod render-kind :default [node _depth]
  (or (:src node)
      (throw (ex-info "a node with neither a modelled kind nor :src cannot be rendered"
                      {:error :render/unrenderable :kind (:kind node)}))))

(defmethod render-kind :zig/identifier [{:keys [name src]} _]
  (or name src))

(defmethod render-kind :zig/number [{:keys [value src]} _]
  (or (some-> value str) src))

(defmethod render-kind :zig/string [{:keys [value src]} _]
  (or (some-> value pr-str) src))

(defmethod render-kind :zig/enum-literal [{:keys [name src]} _]
  (if name (str "." name) src))

(defmethod render-kind :zig/unreachable [_ _] "unreachable")

(defmethod render-kind :zig/binary [{:keys [op lhs rhs]} depth]
  (str (render* lhs depth) " " op " " (render* rhs depth)))

(defmethod render-kind :zig/prefix [{:keys [op operand]} depth]
  (str op (render* operand depth)))

(defmethod render-kind :zig/grouped [{:keys [expr]} depth]
  (str "(" (render* expr depth) ")"))

(defmethod render-kind :zig/field-access [{:keys [target field]} depth]
  (str (render* target depth) "." field))

(defmethod render-kind :zig/deref [{:keys [target]} depth]
  (str (render* target depth) ".*"))

(defmethod render-kind :zig/unwrap-optional [{:keys [target]} depth]
  (str (render* target depth) ".?"))

(defmethod render-kind :zig/array-access [{:keys [target index]} depth]
  (str (render* target depth) "[" (render* index depth) "]"))

(defmethod render-kind :zig/call [{:keys [callee args]} depth]
  (str (render* callee depth) "(" (render-seq args depth ", ") ")"))

(defmethod render-kind :zig/builtin-call [{:keys [name args]} depth]
  (str (if (str/starts-with? (str name) "@") name (str "@" name))
       "(" (render-seq args depth ", ") ")"))

(defmethod render-kind :zig/ptr-type [{:keys [size const? child]} depth]
  (str (case (or size :one) :one "*" :many "[*]" :slice "[]" "*")
       (when const? "const ")
       (render* child depth)))

(defmethod render-kind :zig/optional-type [{:keys [child]} depth]
  (str "?" (render* child depth)))

(defmethod render-kind :zig/error-union [{:keys [lhs rhs]} depth]
  (str (when lhs (render* lhs depth)) "!" (render* rhs depth)))

(defmethod render-kind :zig/return [{:keys [expr]} depth]
  (if expr (str "return " (render* expr depth)) "return"))

(defmethod render-kind :zig/block [{:keys [stmts]} depth]
  (if-let [body (block-body stmts depth)]
    (str "{\n" body "\n" (ind depth) "}")
    "{}"))

(defmethod render-kind :zig/struct-init [{:keys [type fields]} depth]
  (str (if type (render* type depth) ".")
       "{ "
       (str/join ", " (map (fn [[k v]] (str "." (clojure.core/name k) " = " (render* v depth))) fields))
       " }"))

(defmethod render-kind :zig/array-init [{:keys [type items]} depth]
  (str (if type (render* type depth) ".")
       "{ " (render-seq items depth ", ") " }"))

(defmethod render-kind :zig/var-decl
  [{:keys [pub? mutable? name type init]} depth]
  (str (when pub? "pub ")
       (if mutable? "var " "const ")
       name
       (when type (str ": " (render* type depth)))
       (when init (str " = " (render* init depth)))))

(defmethod render-kind :zig/fn-decl
  [{:keys [pub? export? name] :as node} depth]
  (let [ps (params (:params node) depth)
        ret (some-> (:return node) (render* depth))
        body (:body node)
        stmts (:stmts body)]
    (str (when pub? "pub ")
         (when export? "export ")
         "fn " name "(" ps ") " (or ret "void") " "
         (if (seq stmts)
           (str "{\n" (block-body stmts depth) "\n" (ind depth) "}")
           "{}"))))

(defmethod render-kind :zig/test-decl [{:keys [name body]} depth]
  (let [stmts (:stmts body)]
    (str "test " (when name (str (pr-str name) " "))
         (if (seq stmts)
           (str "{\n" (block-body stmts depth) "\n" (ind depth) "}")
           "{}"))))

(defn- render*
  "Render `node` at `depth`. A string passes through as already-rendered text,
   which is what lets a caller splice source it does not want modelled."
  [node depth]
  (cond
    (string? node) node
    (nil? node) ""
    :else (render-kind node depth)))

(def ^:private brace-terminated
  "Kinds whose top-level form ends in a closing brace.

   Zig terminates a DECLARATION with `;` and a BLOCK with `}`, and the
   distinction is syntactic rather than stylistic: `pub fn f() void {};` does
   not compile. `const Foo = struct {...};` is a var-decl whose initialiser
   happens to be a container, so it keeps its semicolon and is correctly
   absent from this set."
  #{:zig/fn-decl :zig/test-decl})

(defn- terminator
  "What follows `decl` at file scope: a semicolon, or nothing."
  [decl]
  (if (brace-terminated (:kind decl)) "" ";"))

(defn render
  "One node -> its Zig source text.

   Renders structurally where the kind is modelled and from `:src` otherwise,
   so an unmodelled kind costs fidelity of STRUCTURE, never bytes."
  [node]
  (render* node 0))

(defn render-file
  "A file node -> the whole file's Zig source text.

   A PARSED file renders as its own `:src`, and that ordering is the whole
   round-trip law. A file's bytes are not the concatenation of its
   declarations: comments, blank lines, `//!` module docs and anything between
   declarations belong to the file and to no declaration. Rebuilding a parsed
   file from its `:decls` therefore DELETES all of that, which the law catches
   as `render . parse` not being the identity.

   A CONSTRUCTED file has no `:src`, and is built from its declarations,
   separated by the blank line `zig fmt` leaves between top-level forms."
  [file]
  (cond
    (string? file) file
    (:src file) (:src file)

    (seq (:decls file))
    (str (str/join "\n\n" (map #(str (render* % 0) (terminator %)) (:decls file)))
         "\n")

    :else ""))
