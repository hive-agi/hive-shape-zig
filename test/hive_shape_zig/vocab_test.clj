(ns hive-shape-zig.vocab-test
  "The vocabulary gate.

   These tests exist so that a Zig toolchain upgrade FAILS rather than
   silently widening the set of nodes this tier cannot see. A hand-written
   kind list goes stale invisibly; a derived one goes stale loudly, and only
   if something asserts the derivation is still total."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-zig.schema :as s]))

(deftest the-derived-universe-is-present-and-plausible
  (testing "the resource is the toolchain's own enum, not a list in this repo"
    (let [tags (s/declared-tags)]
      (is (seq tags) "node-tags.edn is missing or empty; regenerate with dev/zigast/census -vocab")
      (is (contains? tags "fn_decl"))
      (is (contains? tags "simple_var_decl"))
      (is (contains? tags "root"))
      (is (> (count tags) 100)
          "std.zig.Ast declares well over a hundred tags; a short list means the
           resource was written by hand or truncated"))))

(deftest the-mapping-is-total-over-the-derived-universe
  (testing "every declared tag has a kind"
    (is (= #{} (s/unmapped-tags))
        (str "these Node.Tags have no kind. Either map them in "
             "hive-shape-zig.schema, or the toolchain grew tags this tier has "
             "not been taught: " (pr-str (s/unmapped-tags))))))

(deftest the-mapping-collapses-packing-but-not-meaning
  (testing "arity spellings of one construct are one kind"
    (is (= (s/tag->kind "call_one") (s/tag->kind "call") (s/tag->kind "call_comma")))
    (is (= (s/tag->kind "block") (s/tag->kind "block_two") (s/tag->kind "block_semicolon")))
    (is (= (s/tag->kind "struct_init") (s/tag->kind "struct_init_dot_two_comma"))))

  (testing "a longest-suffix bug would send these to different kinds"
    ;; array_init_dot_two_comma ends with _two_comma as well as _dot_two_comma.
    (is (= :zig/array-init (s/tag->kind "array_init_dot_two_comma")))
    (is (= :zig/struct-init (s/tag->kind "struct_init_dot_two_comma"))))

  (testing "stacked suffixes strip down to a tag with an explicit kind"
    (is (= :zig/container-decl (s/tag->kind "tagged_union_enum_tag_trailing"))))

  (testing "constructs that differ in MEANING stay apart"
    (is (not= (s/tag->kind "call") (s/tag->kind "builtin_call")))
    (is (not= (s/tag->kind "array_init") (s/tag->kind "struct_init")))
    (is (not= (s/tag->kind "switch") (s/tag->kind "switch_case")))))

(deftest operators-carry-their-source-spelling
  (testing "an infix tag knows how it is written"
    (is (= "+" (get s/binary-operators "add")))
    (is (= "+=" (get s/binary-operators "assign_add")))
    (is (= "orelse" (get s/binary-operators "orelse")))
    (is (= :zig/binary (s/tag->kind "add"))))

  (testing "wrapping and saturating arithmetic are distinct operators, not one"
    (is (apply distinct? (map s/binary-operators ["add" "add_wrap" "add_sat"])))))

(deftest validate-is-total
  (testing "the :validate entry answers false and never throws"
    (is (true? (s/node? {:kind :zig/identifier :src "x"})))
    (is (false? (s/node? {:kind :not-a-kind :src "x"})))
    (is (false? (s/node? {:kind :zig/identifier}))  "src is mandatory")
    (is (false? (s/node? nil)))
    (is (false? (s/node? 42)))
    (is (false? (s/node? "const a = 1;")))
    (is (false? (s/node? [])))))
