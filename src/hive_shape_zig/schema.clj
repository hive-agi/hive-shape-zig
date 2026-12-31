;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.schema
  "malli value objects for the Zig form vocabulary.

   The node universe is DERIVED, never typed out. `resources/hive_shape_zig/
   node-tags.edn` holds every `std.zig.Ast.Node.Tag` this toolchain declares,
   obtained by REFLECTION over the enum rather than by parsing Ast.zig as text.
   Regenerate with

       dev/zigast/census -vocab > resources/hive_shape_zig/node-tags.edn

   Measured 2026-09-07 against zig 0.16.0: 164 tags. A text scrape of the same
   file had said 152, which is the argument for reflection in one number.

   What this namespace OWNS is the MAPPING of that vocabulary onto kinds, and
   only that half. `tag->kind` must be TOTAL over the resource; `vocab-test`
   is the gate, so a Zig release that grows a tag fails a test rather than
   going silently unmodelled."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; The derived universe
;; =============================================================================

(def ^:private tags-resource "hive_shape_zig/node-tags.edn")

(defn declared-tags
  "Every Node.Tag this build's resource declares, as a set of strings.

   Reads the resource each call rather than caching: it is small, and a stale
   cache of the vocabulary is exactly the failure the resource exists to
   prevent."
  []
  (-> (io/resource tags-resource) slurp edn/read-string :tags set))

;; =============================================================================
;; tag -> kind
;;
;; Zig's tags are ARITY-FLAVOURED. `call_one`, `call`, `call_comma` are one
;; construct recorded three ways so the parser can pack small nodes without a
;; side allocation. That distinction belongs to the parser, not to a form
;; vocabulary, so the mapping is deliberately many-to-one and the suffixes are
;; stripped by rule instead of by 163 table rows.
;; =============================================================================

(def ^:private packing-suffixes
  "Suffixes that record only HOW the parser packed a node's children.

   Sorted LONGEST FIRST, which is not cosmetic: `array_init_dot_two_comma`
   ends with `_two_comma` as well as with `_dot_two_comma`, and stripping the
   shorter one leaves `array_init_dot`, a tag that exists in no table.

   `_arg` is here too, though it is not packing: `container_decl_arg` is
   `enum(u8)` rather than `enum`. The argument is a CHILD, so it changes the
   node's contents and not its kind."
  (->> ["_dot_two_comma" "_two_semicolon" "_dot_two" "_dot_comma"
        "_two_trailing" "_one_comma" "_two_comma" "_semicolon" "_trailing"
        "_comma" "_arg" "_dot" "_one" "_two" "_simple" "_multi"]
       (sort-by (comp - count))
       vec))

(defn- strip-packing
  "Drop packing suffixes from `tag`, longest match first, repeatedly.

   Repeatedly because Zig stacks them: `tagged_union_enum_tag_trailing` is a
   trailing-comma spelling of `tagged_union_enum_tag`, which is itself a
   distinct spelling of a container declaration."
  [tag]
  (loop [t tag]
    (if-let [s (some (fn [s] (when (and (str/ends-with? t s)
                                        (> (count t) (count s)))
                               s))
                     packing-suffixes)]
      (recur (subs t 0 (- (count t) (count s))))
      t)))

(def binary-operators
  "Tag -> the operator's source spelling, for every INFIX node.

   Zig spells each operator as its own tag rather than as an operator field,
   so this table is where the two representations meet. Assignment is infix
   here too: `a += b` is one node with two children, exactly like `a + b`."
  {"equal_equal" "==" "bang_equal" "!=" "less_than" "<" "greater_than" ">"
   "less_or_equal" "<=" "greater_or_equal" ">="
   "assign_mul" "*=" "assign_div" "/=" "assign_mod" "%=" "assign_add" "+="
   "assign_sub" "-=" "assign_shl" "<<=" "assign_shl_sat" "<<|="
   "assign_shr" ">>=" "assign_bit_and" "&=" "assign_bit_xor" "^="
   "assign_bit_or" "|=" "assign_mul_wrap" "*%=" "assign_add_wrap" "+%="
   "assign_sub_wrap" "-%=" "assign_mul_sat" "*|=" "assign_add_sat" "+|="
   "assign_sub_sat" "-|=" "assign" "="
   "merge_error_sets" "||" "mul" "*" "div" "/" "mod" "%" "array_mult" "**"
   "mul_wrap" "*%" "mul_sat" "*|" "add" "+" "sub" "-" "array_cat" "++"
   "add_wrap" "+%" "sub_wrap" "-%" "add_sat" "+|" "sub_sat" "-|"
   "shl" "<<" "shl_sat" "<<|" "shr" ">>"
   "bit_and" "&" "bit_xor" "^" "bit_or" "|"
   "orelse" "orelse" "bool_and" "and" "bool_or" "or"
   "error_union" "!" "catch" "catch"})

(def prefix-operators
  "Tag -> the operator's source spelling, for every PREFIX node."
  {"bool_not" "!" "negation" "-" "bit_not" "~" "negation_wrap" "-%"
   "address_of" "&" "try" "try " "optional_type" "?"
   "comptime" "comptime " "nosuspend" "nosuspend " "suspend" "suspend "
   "resume" "resume " "defer" "defer " "errdefer" "errdefer "
   "return" "return" "break" "break" "continue" "continue"})

(def ^:private explicit-kinds
  "Tags whose kind is not derived from the packing rule."
  {"root"                    :zig/file
   "test_decl"               :zig/test-decl
   "global_var_decl"         :zig/var-decl
   "local_var_decl"          :zig/var-decl
   "simple_var_decl"         :zig/var-decl
   "aligned_var_decl"        :zig/var-decl
   "assign_destructure"      :zig/assign-destructure
   "field_access"            :zig/field-access
   "unwrap_optional"         :zig/unwrap-optional
   "deref"                   :zig/deref
   "array_access"            :zig/array-access
   "array_type"              :zig/array-type
   "array_type_sentinel"     :zig/array-type
   "ptr_type_aligned"        :zig/ptr-type
   "ptr_type_sentinel"       :zig/ptr-type
   "ptr_type"                :zig/ptr-type
   "ptr_type_bit_range"      :zig/ptr-type
   "slice_open"              :zig/slice
   "slice"                   :zig/slice
   "slice_sentinel"          :zig/slice
   "switch_range"            :zig/switch-range
   "for_range"               :zig/for-range
   "fn_decl"                 :zig/fn-decl
   "anyframe_type"           :zig/anyframe-type
   "anyframe_literal"        :zig/anyframe-literal
   "char_literal"            :zig/char
   "number_literal"          :zig/number
   "unreachable_literal"     :zig/unreachable
   "identifier"              :zig/identifier
   "enum_literal"            :zig/enum-literal
   "string_literal"          :zig/string
   "multiline_string_literal" :zig/multiline-string
   "grouped_expression"      :zig/grouped
   "error_set_decl"          :zig/error-set-decl
   "error_value"             :zig/error-value
   "asm_output"              :zig/asm-output
   "asm_input"               :zig/asm-input
   "tagged_union"            :zig/container-decl
   "tagged_union_enum_tag"   :zig/container-decl
   "container_field_init"    :zig/container-field
   "container_field_align"   :zig/container-field
   "container_field"         :zig/container-field})

(def ^:private base-kinds
  "Packing-stripped tag -> kind, for the families the rule reaches."
  {"call"          :zig/call
   "builtin_call"  :zig/builtin-call
   "struct_init"   :zig/struct-init
   "array_init"    :zig/array-init
   "container_decl" :zig/container-decl
   "tagged_union"  :zig/container-decl
   "block"         :zig/block
   "switch"        :zig/switch
   "switch_case"   :zig/switch-case
   "switch_case_inline" :zig/switch-case
   "while"         :zig/while
   "while_cont"    :zig/while
   "for"           :zig/for
   "if"            :zig/if
   "fn_proto"      :zig/fn-proto
   "asm"           :zig/asm})

(defn tag->kind
  "The kind `tag` maps onto, or nil when this tier does not model it.

   Total over `declared-tags` by construction, and `vocab-test` is what keeps
   that true across a toolchain upgrade. The stripped spelling is consulted
   against BOTH tables, because a packing suffix can sit on top of a tag that
   already has an explicit kind."
  [tag]
  (let [t (name tag)
        stripped (strip-packing t)]
    (or (explicit-kinds t)
        (when (binary-operators t) :zig/binary)
        (when (prefix-operators t) :zig/prefix)
        (base-kinds stripped)
        (explicit-kinds stripped))))

(defn unmapped-tags
  "Every declared tag `tag->kind` does not answer for. Empty is the invariant."
  []
  (into (sorted-set) (remove tag->kind) (declared-tags)))

;; =============================================================================
;; The node value objects
;;
;; Every node carries `:src`, the exact bytes it was parsed from. That is what
;; makes the tier useful before the vocabulary is complete: a kind the renderer
;; does not model structurally still renders, from its own source, and a
;; consumer's edit still lands. `:structured?` is how a caller tells the two
;; apart, and the parse probe is what measures the ratio.
;; =============================================================================

(def Kind
  "A kind this tier knows. Derived from the mapping, so it cannot drift from it."
  (into [:enum] (sort (distinct (concat (vals explicit-kinds)
                                        (vals base-kinds)
                                        [:zig/binary :zig/prefix])))))

(def Node
  "One Zig node.

   `:src` is mandatory and exact. `:children` is present when the node was
   modelled structurally; its absence means the node renders from `:src` alone
   and is a stated limit, not a failure."
  [:schema {:registry {::node [:map
                               [:kind Kind]
                               [:src :string]
                               [:tag {:optional true} :string]
                               [:op {:optional true} :string]
                               [:name {:optional true} :string]
                               [:structured? {:optional true} :boolean]
                               [:children {:optional true}
                                [:sequential [:ref ::node]]]]}}
   ::node])

(def File
  "A parsed file: its declarations, and the bytes they came from."
  [:map
   [:kind [:= :zig/file]]
   [:src :string]
   [:decls [:sequential Node]]])

(def ^:private valid-node? (m/validator Node))
(def ^:private valid-file? (m/validator File))

(defn node?
  "True iff `x` is a node this tier can render.

   The tier's `:validate` entry. TOTAL: answers false rather than throwing for
   anything that is not a node, because a validator that throws on invalid
   input cannot be used to ask whether input is valid."
  [x]
  (boolean (and (map? x) (or (valid-node? x) (valid-file? x)))))

(m/=> tag->kind [:=> [:cat [:or :string :keyword :symbol]] [:maybe :keyword]])
(m/=> node? [:=> [:cat :any] :boolean])
