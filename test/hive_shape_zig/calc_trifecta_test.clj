(ns hive-shape-zig.calc-trifecta-test
  "Golden + property + mutation over the CALCULATION stratum.

   This stratum did not exist until the arithmetic was lifted out of
   `hive-shape-zig.edit`, where it was private. The mutation arm rebinds a var
   root, so a private fn cannot be a subject: extracting it was the
   prerequisite, not a tidy-up.

   Every mutant answers WITHOUT calling the fn it replaces, so a surviving
   mutant means the assertions are decorative. Never run the mutation arm in
   parallel: it mutates global var roots."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-zig.calc.lines :as lines]
            [hive-test.trifecta :refer [deftrifecta]]))

(def gen-line
  (gen/elements ["" "    " "const std = @import(\"std\");"
                 "pub fn add(a: i32, b: i32) i32 {" "    return a + b;" "}"
                 "// a comment" "const s = \"a { brace in a string\";"
                 "test \"it works\" {"]))

(def gen-source
  (gen/fmap #(str/join "\n" %) (gen/vector gen-line 0 10)))

;; =============================================================================
;; Golden + mutation
;; =============================================================================

(deftrifecta depth-delta-trifecta hive-shape-zig.calc.lines/depth-delta
  {:golden-path "test/golden/edn/lines-depth-delta.edn"
   :cases {:opens "pub fn f() void {"
           :closes "}"
           :balanced "const x = .{};"
           :brace-in-a-string "const s = \"a { brace\";"
           :brace-in-a-comment "// } not a brace"
           :escaped-quote "const s = \"\\\" { \";"
           :plain "    return a + b;"
           :empty ""}
   :gen gen-line
   :num-tests 150
   :mutations [["always-zero" (fn [_] 0)]
               ["counts-inside-strings"
                (fn [l] (- (count (filter #{\{} (str l)))
                           (count (filter #{\}} (str l)))))]
               ["ignores-comments-only"
                (fn [l] (let [c (first (str/split (str l) #"//" 2))]
                          (- (count (filter #{\{} c))
                             (count (filter #{\}} c)))))]]})

(deftrifecta terminated?-trifecta hive-shape-zig.calc.lines/terminated?
  {:golden-path "test/golden/edn/lines-terminated.edn"
   :cases {:semicolon "const x = 1;"
           :brace "}"
           :trailing-space "}   "
           :open-brace "pub fn f() void {"
           :comma "    .a = 1,"
           :empty ""}
   :gen gen-line
   :num-tests 150
   :mutations [["always-true" (fn [_] true)]
               ["semicolon-only" (fn [l] (str/ends-with? (str/trimr (str l)) ";"))]
               ["no-trim" (fn [l] (or (str/ends-with? (str l) ";")
                                      (str/ends-with? (str l) "}")))]]})

(deftrifecta slice-trifecta hive-shape-zig.calc.lines/slice
  {:golden-path "test/golden/edn/lines-slice.edn"
   :apply? true
   :cases {:middle ["a\nb\nc\nd" 2 3]
           :whole ["a\nb\nc" 1 3]
           :single ["a\nb\nc" 2 2]
           :past-end ["a\nb" 1 99]
           :before-start ["a\nb" 0 0]
           :inverted ["a\nb\nc" 3 1]
           :empty-source ["" 1 1]}
   :gen (gen/tuple gen-source (gen/choose -1 6) (gen/choose -1 12))
   :num-tests 150
   :mutations [["always-empty" (fn [_ _ _] "")]
               ["off-by-one-start"
                (fn [s a b]
                  (let [ls (vec (str/split (str s) #"\n" -1))
                        lo (max 0 a)]
                    (str/join "\n" (subvec ls lo (min (count ls) (max lo b))))))]]})

(deftrifecta declaration-end-trifecta hive-shape-zig.calc.lines/declaration-end
  {:golden-path "test/golden/edn/lines-declaration-end.edn"
   :apply? true
   :cases {:one-liner ["const x = 1;\n" 1]
           :braced ["pub fn f() void {\n    return;\n}\n" 1]
           :nested ["pub fn f() void {\n    if (a) {\n        b();\n    }\n}\n" 1]
           :brace-in-a-string ["const s = \"{\";\n" 1]
           :unterminated ["pub fn f() void {\n    return;\n" 1]
           :out-of-range ["const x = 1;\n" 9]
           ;; The case that makes the terminator check load-bearing. Brace
           ;; depth is zero on the FIRST line here, because depth counts only
           ;; braces and this continuation is parenthesised. Without the
           ;; terminator condition the extent would stop at line 1 and the
           ;; edit would cut a declaration in half. The mutation arm found
           ;; this hole: every other case above passes with the check removed.
           :parenthesised-continuation
           ["const x = compute(\n    a,\n);\n" 1]
           :multi-line-call-inside-a-fn
           ["pub fn f() void {\n    g(\n        a,\n    );\n}\n" 1]}
   :gen (gen/tuple gen-source (gen/choose 1 6))
   :num-tests 150
   :mutations [["always-the-start" (fn [_ start] start)]
               ["always-nil" (fn [_ _] nil)]
               ["ignores-the-terminator"
                (fn [s start]
                  (let [ls (lines/split-lines* s)]
                    (loop [i (dec start) d 0]
                      (when (< i (count ls))
                        (let [d' (+ d (lines/depth-delta (nth ls i)))]
                          (if (<= d' 0) (inc i) (recur (inc i) d')))))))]]})

;; =============================================================================
;; Laws
;; =============================================================================

(defspec slice-is-a-substring-of-its-source 200
  (prop/for-all [s gen-source a (gen/choose -1 8) b (gen/choose -1 12)]
    (str/includes? s (lines/slice s a b))))

(defspec splicing-a-slice-back-is-identity 200
  (prop/for-all [s gen-source a (gen/choose 1 6) b (gen/choose 1 6)]
    (let [a' (min a b), b' (max a b)]
      (or (not (lines/contains-extent? s a' b'))
          (= s (lines/splice s a' b' (lines/slice s a' b')))))))

(defspec with-separator-never-narrows 200
  (prop/for-all [s gen-source a (gen/choose 1 6) b (gen/choose 1 6)]
    (let [a' (min a b), b' (max a b)
          [x y] (lines/with-separator s a' b')]
      (and (<= x a') (>= y b')))))

(defspec a-declaration-end-is-at-or-after-its-start 200
  (prop/for-all [s gen-source start (gen/choose 1 8)]
    (let [e (lines/declaration-end s start)]
      (or (nil? e) (and (>= e start) (<= e (lines/line-count s)))))))

(defspec depth-delta-ignores-what-is-inside-a-string 200
  (prop/for-all [n (gen/choose 0 4)]
    (zero? (lines/depth-delta (str "const s = \"" (apply str (repeat n "{")) "\";")))))

(defspec splice-with-nil-deletes-a-line 100
  (prop/for-all [s gen-source a (gen/choose 1 5)]
    ;; At least TWO lines. A one-line source cannot lose its only line: the
    ;; empty string still splits to one (empty) line, so the count floor is 1
    ;; and the invariant is only about sources above it.
    (or (not (lines/contains-extent? s a a))
        (< (lines/line-count s) 2)
        (= (dec (lines/line-count s)) (lines/line-count (lines/splice s a a nil))))))

(defspec splice-with-an-empty-string-keeps-the-line-count 100
  (prop/for-all [s gen-source a (gen/choose 1 5)]
    (or (not (lines/contains-extent? s a a))
        (= (lines/line-count s) (lines/line-count (lines/splice s a a ""))))))

;; =============================================================================
;; The regression the Rust leg found, asserted here too
;; =============================================================================

(deftest splice-tells-delete-apart-from-replace-with-an-empty-line
  (testing "(seq \"\") is nil, so a truthiness test silently turns one into the other"
    (is (= "\n" (lines/splice "\n" 2 2 ""))
        "an empty replacement is ONE empty line")
    (is (= "a\nc" (lines/splice "a\nb\nc" 2 2 nil))
        "nil is a deletion")))
