(ns hive-shape-zig.evidence-test
  "The Zig tier's evidence entries, held to hive-shape's judgement.

   Golden + property + mutation over the type-spelling CALCULATION, then the
   two entries over declaration VALUES built by hand, so nothing here needs
   `zig` on the PATH: the entries read `:src` text, and a hand-built
   declaration carries the same `:src` the parser would."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-shape-zig.calc.body :as body]
            [hive-shape-zig.calc.signature :as sig]
            [hive-shape-zig.descriptor :as d]
            [hive-shape-zig.evidence :as ev]
            [hive-shape.lang.evidence :as evidence]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private gen-spelling
  (gen/one-of [(gen/elements (keys sig/type-spellings))
               (gen/elements ["void" "u7" "?i32" "*const u8" "anytype" "[]i32" "Foo"])
               (gen/fmap #(str "  " % "  ") (gen/elements (keys sig/type-spellings)))]))

(deftrifecta schema-for-trifecta hive-shape-zig.calc.signature/schema-for
  {:golden-path "test/golden/edn/signature-schema-for.edn"
   :cases {:signed "i32"
           :unsigned "u8"
           :usize "usize"
           :float "f64"
           :bool "bool"
           :byte-slice "[]const u8"
           :padded "  i64 "
           :void "void"
           :optional "?i32"
           :pointer "*const u8"
           :arbitrary-width "u7"}
   :gen gen-spelling
   :num-tests 150
   :mutations [["always-int" (fn [_] :int)]
               ["unsigned-as-int" (fn [s] (if (str/starts-with? (str/trim (str s)) "u") :int (sig/type-spellings (str/trim (str s)) :any)))]
               ["no-trim" (fn [s] (get sig/type-spellings (str s) :any))]]})

(defn- decl
  "A declaration value carrying `src`, the shape `:parse` answers."
  [src]
  {:kind :zig/fn-decl :src src :tag "fn_decl"})

(def ^:private add
  (decl "pub fn add(a: i32, b: i32) i32 {\n    return a + b;\n}"))

(deftest the-signature-reader
  (is (= {:name "add" :params [{:name "a" :type "i32"} {:name "b" :type "i32"}] :ret "i32"}
         (sig/read-signature (:src add))))
  (is (= {:name "f" :params [] :ret "void"} (sig/read-signature "fn f() void {}")))
  (is (= {:name "g" :params [{:name "xs" :type "[]const u8"}] :ret "usize"}
         (sig/read-signature "pub fn g(xs: []const u8) usize {\n    return xs.len;\n}")))
  (is (nil? (sig/read-signature "const std = @import(\"std\");")))
  (is (nil? (sig/read-signature "const S = struct { a: i32 };"))))

(deftest the-body-reader
  (is (= {:form '(+ a b)} (body/read-body "return a + b;")))
  (is (= {:form '(if (< a b) a b)} (body/read-body "if (a < b) {\n return a;\n} else {\n return b;\n}")))
  (is (= {:form '(if (< a b) a b)} (body/read-body "return if (a < b) a else b;")))
  (is (= {:form '(fact (- n 1))} (body/read-body "return fact(n - 1);")))
  (testing "every way out names the construct"
    (is (= "while" (:construct (body/read-body "while (true) {}"))))
    (is (= "var" (:construct (body/read-body "var x = 1;\nreturn x;"))))
    (is (= "multiple-statements" (:construct (body/read-body "return a; return b;"))))
    (is (= "if-without-else" (:construct (body/read-body "if (a) { return 1; }"))))
    (is (= "empty-body" (:construct (body/read-body "   "))))))

(deftest contract-and-lower-over-add
  (is (= {:schema [:=> [:cat :int :int] :int] :unmapped [] :arity 2} (ev/contract add)))
  (is (= {:name 'add :params '[a b] :body '(+ a b)} (ev/lower add)))
  (is (= '[(malli.core/=> add [:=> [:cat :int :int] :int])
           (ansatz.core/defn add [a b] (+ a b))]
         (:forms (evidence/lift d/descriptor add)))))

(deftest refusals-are-named
  (testing "a void function is unmapped, never total"
    (let [d (decl "pub fn main() void {\n    return;\n}")]
      (is (= ["void"] (:unmapped (ev/contract d))))
      (is (= [:unmapped-type :non-kernel-type :unsupported-construct]
             (:reasons (evidence/provable d/descriptor d))))))
  (testing "a declaration that is not a function has no contract"
    (let [d (decl "const std = @import(\"std\");")]
      (is (nil? (ev/contract d)))
      (is (= {:error :no-signature} (ev/lower d)))
      (is (= [:no-contract :no-signature] (:reasons (evidence/provable d/descriptor d))))))
  (testing "inequality reaches the kernel's own refusal"
    (let [d (decl "pub fn differs(a: i32, b: i32) bool {\n    return a != b;\n}")]
      (is (= {:name 'differs :params '[a b] :body '(!= a b)} (ev/lower d)))
      (is (= [:inequality] (:reasons (evidence/provable d/descriptor d))))))
  (testing "an unsigned parameter is a bounded int"
    (is (= [:=> [:cat [:int {:min 0}]] [:int {:min 0}]]
           (:schema (ev/contract (decl "fn twice(n: u32) u32 {\n    return n * 2;\n}")))))))
