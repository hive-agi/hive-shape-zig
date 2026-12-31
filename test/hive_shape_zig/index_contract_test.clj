;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.index-contract-test
  "IndexNode's `:label` is the KIND WORD, and a consumer DROPS a row whose
   label it does not recognise.

   hive-shape's `IndexNode` types `:label` as a bare `:string`, so the
   vocabulary itself is nowhere in the shared library: it is spelled in the Go
   tier's helper (`resources/goast/index.go` emits \"Function\", \"Method\",
   \"Type\", \"Variable\", \"Constant\") and read back in hive-carto's
   `tier-analyzer/label->kind`, whose `:default-kind nil` drops any other
   label WITHOUT a warning. An implicit contract plus a silent consumer is
   how this tier shipped a label that was the declaration's own NAME.

   The cost, measured 2026-09-10 on ClojureWasm: every Zig node dropped, 317
   of 385 files counted barren, and mounting the tier FROZE the index it had
   just claimed, because the generic engine leaves a claimed extension alone.
   Nothing failed. `carto auto` answered `indexed? true`, `insert-form`
   answered `reindexed? true`, and `read-form` went on resolving stale line
   numbers, so a qn eventually read back a DIFFERENT declaration than the one
   it named.

   `vocabulary` is duplicated here on purpose, and it is the smaller wrong:
   its rightful home is hive-shape, which is an mvn PIN here (0.5.156), so
   moving it there is release-gated. The duplicate carries the pointer."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-zig.index :as index]
            [hive-shape-zig.parse.zigast :as zigast]
            [clojure.set :as set]))

(def ^:private vocabulary
  "Labels a consumer resolves to a kind. SSOT belongs in hive-shape; until
   that release lands, a label outside this set is dropped in silence."
  #{"Function" "Method" "Struct" "Interface" "Type" "Class"
    "Variable" "Constant" "Module"})

(def ^:private toolchain?
  (:available? (index/index-module "." {:probe? true})))

(defn- nodes-of [root] (:nodes (index/index-module root {})))

(def ^:private root
  "This repository's own source tree: Zig-free, so it cannot be the fixture.
   The tier is pointed at its Zig corpus instead, and the test is skipped
   when that corpus is absent rather than passing vacuously."
  "/home/charlie/PP/ClojureWasm/src/runtime/collection/transient")

(defn- corpus? []
  (and toolchain? (.isDirectory (java.io.File. ^String root))))

(deftest every-label-is-a-kind-word-a-consumer-resolves
  (if-not (corpus?)
    (println "SKIP every-label-is-a-kind-word: no zig toolchain or corpus at" root)
    (let [nodes (nodes-of root)]
      (testing "the fixture is not vacuous"
        (is (pos? (count nodes))))
      (testing "no label falls outside the vocabulary a consumer resolves"
        (is (= #{} (set/difference (set (map :label nodes)) vocabulary))
            (str "a label outside the vocabulary is DROPPED by hive-carto's "
                 "promoter without a warning, so the tier indexes nothing"))))))

(deftest a-label-is-never-the-declarations-own-name
  (if-not (corpus?)
    (println "SKIP a-label-is-never-the-declarations-own-name: no corpus")
    (let [nodes (nodes-of root)
          named (filter #(= (:label %) (:name %)) nodes)]
      (testing "the exact regression of 2026-09-10: :label carried the name"
        (is (empty? named)
            (str "these nodes label themselves with their own name: "
                 (str/join ", " (take 5 (map :name named)))))))))

(deftest a-kind-the-vocabulary-cannot-spell-is-dropped-not-mislabelled
  (if-not (corpus?)
    (println "SKIP a-kind-the-vocabulary-cannot-spell-is-dropped: no corpus")
    (let [raw   (:nodes (zigast/index-module root))
          kinds (set (map :kind raw))
          nodes (nodes-of root)]
      (testing "the helper does offer a kind this tier cannot spell"
        (is (contains? kinds "field")
            "fixture must contain a struct field, or this law is vacuous"))
      (testing "and it is absent rather than given a label that would mislead"
        (is (< (count nodes) (count raw)))
        (is (every? vocabulary (map :label nodes)))))))
