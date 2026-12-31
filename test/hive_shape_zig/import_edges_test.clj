;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.import-edges-test
  "The `:imports` edges: golden + property + mutation over the pure
   calculation, one reading of a header, and the golden module end to end.

   The end-to-end case is the one that makes hive-shape's
   `:index/edge-sources-resolve-to-nodes` law measure something: with edges
   present its universe is no longer empty."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-zig.calc.import-edges :as ie]
            [hive-shape-zig.imports :as imports]
            [hive-shape-zig.index :as index]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; One reading of the header
;; =============================================================================

(deftest import-bindings-carry-name-path-and-line
  (let [src "const std = @import(\"std\");\n\nconst store = @import(\"store.zig\");\npub fn f() void {\n    const inner = @import(\"x.zig\");\n}\n"]
    (is (= [{:name "std" :path "std" :line 1}
            {:name "store" :path "store.zig" :line 3}]
           (imports/import-bindings src))
        "a binding nested in a container is not the file's header")
    (is (= ["std" "store.zig"] (imports/imported src))
        "imported is a projection of the same reading")))

;; =============================================================================
;; The calculation
;; =============================================================================

(def ^:private nodes
  [{:id "src.main/std" :name "std" :module "src.main" :file "src/main.zig"}
   {:id "src.main/store" :name "store" :module "src.main" :file "src/main.zig"}
   {:id "src.main/process" :name "process" :module "src.main" :file "src/main.zig"}
   {:id "src.store/Memory" :name "Memory" :module "src.store" :file "src/store.zig"}
   {:id "src.store/Memory.init" :name "init" :module "src.store" :file "src/store.zig"
    :parent "Memory"}
   {:id "src.util.a/b" :name "b" :module "src.util.a" :file "src/util/a.zig"}])

(deftrifecta resolve-path-trifecta hive-shape-zig.calc.import-edges/resolve-path
  {:golden-path "test/golden/edn/import-edges-resolve-path.edn"
   :apply? true
   :cases {:sibling ["src/main.zig" "store.zig"]
           :child ["src/main.zig" "util/a.zig"]
           :parent ["src/util/a.zig" "../store.zig"]
           :root-file ["main.zig" "store.zig"]
           :climbs-out ["src/main.zig" "../../etc/passwd"]
           :absolute ["src/main.zig" "/abs.zig"]
           :bare-name ["src/main.zig" "std"]}
   :gen (gen/tuple (gen/elements ["main.zig" "src/main.zig" "src/util/a.zig"])
                   (gen/elements ["store.zig" "../x.zig" "../../y.zig" "/z.zig" "std" "a/b.zig"]))
   :num-tests 100
   :mutations [["always-nil" (fn [_ _] nil)]
               ["never-normalises" (fn [file path]
                                     (let [dir (or (some-> (re-find #"^(.*)/[^/]*$" file) second) "")]
                                       (if (str/blank? dir) path (str dir "/" path))))]
               ["lets-it-climb-out" (fn [file path]
                                      (let [dir (or (some-> (re-find #"^(.*)/[^/]*$" file) second) "")
                                            p (str (.normalize (java.nio.file.Paths/get dir (into-array String [path]))))]
                                        (when-not (str/starts-with? p "/") p)))]]})

(deftrifecta edges-trifecta hive-shape-zig.calc.import-edges/edges
  {:golden-path "test/golden/edn/import-edges-edges.edn"
   :apply? true
   :cases {:sibling [{:nodes nodes}
                     {"src/main.zig" [{:name "store" :path "store.zig" :line 2}]}]
           :std-is-not-an-edge [{:nodes nodes}
                                {"src/main.zig" [{:name "std" :path "std" :line 1}]}]
           :unindexed-target [{:nodes nodes}
                              {"src/main.zig" [{:name "gone" :path "gone.zig" :line 4}]}]
           :binding-not-a-node [{:nodes nodes}
                                {"src/main.zig" [{:name "ghost" :path "store.zig" :line 5}]}]
           :nested-target [{:nodes nodes}
                           {"src/main.zig" [{:name "store" :path "util/a.zig" :line 2}]}]
           :parent-target [{:nodes nodes}
                           {"src/util/a.zig" [{:name "b" :path "../store.zig" :line 1}]}]
           :nothing [{:nodes nodes} {}]}
   :gen (gen/tuple (gen/return {:nodes nodes})
                   (gen/map (gen/elements ["src/main.zig" "src/util/a.zig" "src/store.zig"])
                            (gen/vector (gen/hash-map :name (gen/elements ["std" "store" "b" "ghost"])
                                                      :path (gen/elements ["std" "store.zig" "../store.zig" "main.zig" "nope.zig"])
                                                      :line gen/s-pos-int)
                                        0 3)
                            {:max-elements 3}))
   :num-tests 100
   :mutations [["always-empty" (fn [_ _] [])]
               ["emits-unresolved-targets"
                (fn [{:keys [nodes]} bbf]
                  (let [bn (into {} (comp (remove :parent) (map (fn [n] [[(:file n) (:name n)] (:id n)]))) nodes)]
                    (into [] (for [[f bs] bbf, {:keys [name path line]} bs
                                   :when (str/ends-with? path ".zig")
                                   :let [from (bn [f name])] :when from]
                               {:from from :to (ie/resolve-path f path) :rel :imports :line line}))))]
               ["from-is-the-module"
                (fn [{:keys [nodes]} bbf]
                  (let [mf (into {} (map (juxt :file :module)) nodes)]
                    (into [] (for [[f bs] bbf, {:keys [path line]} bs
                                   :when (str/ends-with? path ".zig")
                                   :let [to (mf (ie/resolve-path f path))] :when (and to (mf f))]
                               {:from (mf f) :to to :rel :imports :line line}))))]]})

(defspec every-edge-leaves-from-a-reported-node-and-lands-on-a-reported-module 200
  (prop/for-all [bbf (gen/map (gen/elements ["src/main.zig" "src/util/a.zig" "src/store.zig"])
                              (gen/vector (gen/hash-map :name (gen/elements ["std" "store" "b" "ghost"])
                                                        :path (gen/elements ["std" "store.zig" "../store.zig" "main.zig" "nope.zig" "../../out.zig"])
                                                        :line gen/s-pos-int)
                                          0 3)
                              {:max-elements 3})]
    (let [ids (into #{} (map :id) nodes)
          modules (into #{} (map :module) nodes)]
      (every? (fn [{:keys [from to rel]}]
                (and (ids from) (modules to) (= :imports rel)))
              (ie/edges {:nodes nodes} bbf)))))

;; =============================================================================
;; The golden module, end to end
;; =============================================================================

(deftest the-golden-module-imports-store-from-main
  (let [root "test/golden/zigmod"]
    (if-not (and (.isDirectory (java.io.File. root))
                 (:available? (index/index-module root {:probe? true})))
      (is true "no zig toolchain or no golden module here; nothing to measure")
      (let [a (index/index-module root {})
            ids (into #{} (map :id) (:nodes a))]
        (testing "main.zig's `const store = @import(\"store.zig\")` is one edge, and std is none"
          (is (= [{:from "src.main/store" :to "src.store" :rel :imports :line 2}]
                 (:edges a))))
        (testing "the edge leaves from a node the same answer reported, which is what the TCK law checks"
          (is (every? ids (map :from (:edges a)))))
        (testing "stats count what the answer carries"
          (is (= (count (:edges a)) (get-in a [:stats :edges]))))))))
