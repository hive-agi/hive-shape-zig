(ns hive-shape-zig.render-law-test
  "The law that licenses rendering.

       (zig fmt (render form)) = (render form)

   If it holds, the renderer may produce source without consulting the
   formatter, which is what makes rendering a pure function. If it fails, the
   renderer is wrong and no amount of shelling out at call time would fix the
   underlying defect, it would only hide it.

   `zig fmt` is used HERE and in `edit/verify`, and nowhere on the render
   path. That separation is the whole point of having a law."
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-zig.render :as r]))

(defn zig-fmt
  "Run `zig fmt` over `source`, or nil when the toolchain is absent.

   nil rather than a throw, so the absence of a toolchain SKIPS the oracle
   instead of failing it. A test that cannot look has not found anything."
  [source]
  (try
    (let [{:keys [exit out]} (sh/sh "zig" "fmt" "--stdin" :in source)]
      (when (zero? exit) out))
    (catch java.io.IOException _ nil)))

(def toolchain? (some? (zig-fmt "const a = 1;\n")))

(defn- law
  "The fixpoint law for one node, as a file."
  [file]
  (let [rendered (r/render-file file)
        formatted (zig-fmt rendered)]
    {:rendered rendered :formatted formatted :holds? (= rendered formatted)}))

(def ^:private ident (fn [n] {:kind :zig/identifier :name n}))

(def fixtures
  "Nodes built by hand, one per modelled construct.

   Built rather than parsed on purpose: a node round-tripped from source is
   guaranteed to render back to bytes that were already formatted, so it can
   only ever confirm the law trivially. A node CONSTRUCTED from the vocabulary
   is what a code generator actually hands the renderer, and is the case the
   law exists to constrain."
  {:const-decl
   {:decls [{:kind :zig/var-decl :name "answer" :init {:kind :zig/number :value 42}}]}

   :pub-typed-const
   {:decls [{:kind :zig/var-decl :pub? true :name "name"
             :type (ident "[]const u8") :init {:kind :zig/string :value "hive"}}]}

   :var-decl
   {:decls [{:kind :zig/var-decl :mutable? true :name "count"
             :type (ident "usize") :init {:kind :zig/number :value 0}}]}

   :empty-fn
   {:decls [{:kind :zig/fn-decl :pub? true :name "noop" :params [] :return (ident "void")
             :body {:stmts []}}]}

   :fn-with-body
   {:decls [{:kind :zig/fn-decl :pub? true :name "add"
             :params [{:name "a" :type (ident "i32")} {:name "b" :type (ident "i32")}]
             :return (ident "i32")
             :body {:stmts [{:kind :zig/return
                             :expr {:kind :zig/binary :op "+"
                                    :lhs (ident "a") :rhs (ident "b")}}]}}]}

   :nested-block
   {:decls [{:kind :zig/fn-decl :name "two" :params [] :return (ident "void")
             :body {:stmts [{:kind :zig/var-decl :name "x" :init {:kind :zig/number :value 1}}
                            {:kind :zig/var-decl :name "y" :init {:kind :zig/number :value 2}}]}}]}

   :call-and-field
   {:decls [{:kind :zig/fn-decl :name "go" :params [] :return (ident "void")
             :body {:stmts [{:kind :zig/call
                             :callee {:kind :zig/field-access
                                      :target (ident "std") :field "debug"}
                             :args [{:kind :zig/string :value "hi"}]}]}}]}

   :builtin-call
   {:decls [{:kind :zig/var-decl :name "std"
             :init {:kind :zig/builtin-call :name "import"
                    :args [{:kind :zig/string :value "std"}]}}]}

   :struct-init
   {:decls [{:kind :zig/var-decl :name "p"
             :init {:kind :zig/struct-init :type (ident "Point")
                    :fields [[:x {:kind :zig/number :value 1}]
                             [:y {:kind :zig/number :value 2}]]}}]}

   :ptr-and-optional
   {:decls [{:kind :zig/fn-decl :name "f"
             :params [{:name "p" :type {:kind :zig/ptr-type :size :slice
                                        :const? true :child (ident "u8")}}]
             :return {:kind :zig/optional-type :child (ident "usize")}
             :body {:stmts [{:kind :zig/return :expr (ident "null")}]}}]}

   :test-decl
   {:decls [{:kind :zig/test-decl :name "adds"
             :body {:stmts [{:kind :zig/call :callee (ident "try std.testing.expect")
                             :args [{:kind :zig/binary :op "=="
                                     :lhs (ident "1") :rhs (ident "1")}]}]}}]}

   :src-fallback
   {:decls [{:kind :zig/some-kind-we-do-not-model
             :src "const via_src: u8 = 7"}]}})

(deftest the-render-law-holds-for-every-fixture
  (if-not toolchain?
    (println "SKIP render law: no zig on PATH. The law was not measured.")
    (doseq [[id file] fixtures]
      (testing (str "fixpoint for " id)
        (let [{:keys [rendered formatted holds?]} (law file)]
          (is holds?
              (str "zig fmt rewrote the rendering of " id ", so render is wrong.\n"
                   "--- rendered ---\n" rendered
                   "--- zig fmt ---\n" formatted)))))))

(deftest an-unmodelled-kind-renders-from-its-own-bytes
  (testing "a kind with no method falls back to :src rather than throwing"
    (is (= "const via_src: u8 = 7"
           (r/render {:kind :zig/nope :src "const via_src: u8 = 7"}))))

  (testing "a node with neither a modelled kind nor :src is an error, not silence"
    (is (thrown? clojure.lang.ExceptionInfo
                 (r/render {:kind :zig/nope})))))

(deftest layout-is-what-was-measured
  (testing "indentation is four spaces, never a tab"
    (let [out (r/render-file (:fn-with-body fixtures))]
      (is (str/includes? out "\n    return"))
      (is (not (str/includes? out "\t")))))

  (testing "consecutive declarations are NOT column-aligned"
    ;; The Go tier pads a run to its widest entry plus one. zig fmt does not,
    ;; which is why this renderer needs no run bookkeeping at all.
    (let [out (r/render-file (:nested-block fixtures))]
      (is (str/includes? out "const x = 1;"))
      (is (str/includes? out "const y = 2;"))
      (is (not (str/includes? out "const x  = 1;")))))

  (testing "a declaration ends in `;` but a brace-terminated one does not"
    (is (str/ends-with? (str/trim (r/render-file (:const-decl fixtures))) ";"))
    (is (str/ends-with? (str/trim (r/render-file (:empty-fn fixtures))) "{}"))))
