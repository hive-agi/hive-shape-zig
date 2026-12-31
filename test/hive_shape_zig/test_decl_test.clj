;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.test-decl-test
  "A named Zig `test` block is a declaration with a name and a line range,
   in both the parse answer and the index answer. An anonymous `test { }`
   is not collected."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-zig.index :as index]
            [hive-shape-zig.parse.port :as port]
            [hive-shape-zig.parse.zigast :as zigast])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private source
  (str "const std = @import(\"std\");\n"
       "\n"
       "pub fn total(a: u32) u32 {\n"
       "    return a;\n"
       "}\n"
       "\n"
       "test \"adds two\" {\n"
       "    try std.testing.expect(total(2) == 2);\n"
       "}\n"
       "\n"
       "test total {\n"
       "    _ = total(1);\n"
       "}\n"
       "\n"
       "test {\n"
       "    _ = 1;\n"
       "}\n"))

(defn- toolchain? []
  (port/available? zigast/host))

(defn- tests-of [decls]
  (->> decls
       (filter #(= "test" (:kind %)))
       (mapv #(select-keys % [:name :line :end-line]))))

(deftest parse-answers-named-test-blocks-as-declarations
  (if-not (toolchain?)
    (println "SKIP parse-answers-named-test-blocks: no zig toolchain")
    (let [ast (port/ast-of zigast/host source)]
      (is (nil? (:error ast)) (pr-str ast))
      (testing "each named test carries its header as its name and its range"
        (is (= [{:name "test \"adds two\"" :line 7 :end-line 9}
                {:name "test total" :line 11 :end-line 13}]
               (tests-of (:decls ast)))))
      (testing "the decltest does not take the id of the fn it names"
        (is (= 1 (count (filter #(= "total" (:name %)) (:decls ast)))))))))

(deftest index-answers-test-blocks-as-test-functions
  (if-not (toolchain?)
    (println "SKIP index-answers-test-blocks: no zig toolchain")
    (let [dir  (.toFile (Files/createTempDirectory "zig-test-decl" (make-array FileAttribute 0)))
          file (io/file dir "snippet.zig")]
      (try
        (spit file source)
        (let [nodes (:nodes (index/index-module (str dir) {}))
              tests (filter :test nodes)]
          (is (= #{"snippet/test \"adds two\"" "snippet/test total"}
                 (set (map :id tests))))
          (is (every? #(= "Function" (:label %)) tests))
          (is (= [7 9] ((juxt :line :end-line)
                        (first (filter #(= "test \"adds two\"" (:name %)) tests))))))
        (finally
          (.delete file)
          (.delete dir))))))
