(ns hive-shape-zig.tck-test
  "The Zig tier held to hive-shape's conformance kit.

   `hive-shape.lang.tck/conform` runs every law the substrate publishes for a
   language tier against this descriptor and the golden module under
   `test/golden/zigmod`. This namespace turns that report into a gate, so a
   regression in render, extent, edit, imports, index or refs fails the tier's
   own suite instead of surfacing in a consumer.

   A green report is read IN FULL before it is believed. `:ok` only says no
   law FAILED, which is not the same as every law having run: the tally below
   also refuses a law that stopped running, because a skip is how a broken
   entry hides behind a passing suite."
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-zig.descriptor :as d]
            [hive-shape.lang.tck :as tck]
            [hive-shape-zig.parse :as parse]))

(def ^:private toolchain?
  "True when `zig` can be run. Every rung above :rung/descriptor needs it."
  (try (zero? (:exit (sh/sh "zig" "version")))
       (catch java.io.IOException _ false)))

(def ^:private source
  "A small, `zig fmt`-clean file. Written rather than slurped so the fixture's
   line numbers cannot drift when the golden module is edited.

   `add` is the fixture's provable declaration and `differs` its unprovable
   one: both are fully kernel-typed, and only `differs` has a body the kernel
   refuses. New declarations go at the END, so the line-addressed laws keep
   their lines."
  (str/join "\n"
            ["const std = @import(\"std\");"
             ""
             "pub fn add(a: i32, b: i32) i32 {"
             "    return a + b;"
             "}"
             ""
             "pub fn sub(a: i32, b: i32) i32 {"
             "    return a - b;"
             "}"
             ""
             "pub fn differs(a: i32, b: i32) bool {"
             "    return a != b;"
             "}"
             ""]))

(defn- decl
  "The declaration named `n` in `source`, as this tier's own `:parse` answers
   it, or nil when the parse helper is unavailable."
  [n]
  (first (filter #(= n (:name %)) (:decls (parse/parse source)))))

(def ^:private fixture
  "A `hive-shape.lang.tck` Fixture over the golden module.

   `:decl-line` addresses `pub fn add`. `:new-text` is a different body for
   the same declaration, `zig fmt`-clean, so the replace law asserts that
   something changed. `:absent-import` names a path the file certainly does
   not declare, which is what makes the remove-is-a-no-op law falsifiable.

   `:ref-id` is `src.store/Memory.save`, and it is chosen deliberately: the
   golden module declares `save` on BOTH `Memory` and `Null`, so an id scheme
   that could not spell the container would address neither of them.

   `:provable-decl` and `:unprovable-decl` are declaration VALUES as this
   tier's own `:parse` answers them, and are PRESENT only when that parse
   succeeded: an absent key skips the evidence laws, where a nil one would
   fail them for the wrong reason."
  (merge {:source source
          :decl-line 3
          :new-text "pub fn add(a: i32, b: i32) i32 {\n    return b + a;\n}"
          :absent-import "definitely/not/there.zig"
          :root "test/golden/zigmod"
          :ref-id "src.store/Memory.save"}
         (when-let [d (decl "add")] {:provable-decl d})
         (when-let [d (decl "differs")] {:unprovable-decl d})))

(def ^:private passed-floor
  "Laws each rung must PASS. Measured 2026-09-07 against hive-shape's kit,
   and again 2026-09-10 when the kit grew six evidence laws at the
   behaviour rung. Raise a floor when the kit grows; a lower one lets a law
   go quiet."
  {:rung/descriptor 6
   :rung/behaviour 19
   :rung/module 10})

(defn- report [] (tck/conform d/descriptor fixture))

(deftest the-zig-tier-conforms
  (if-not toolchain?
    (println "SKIP tck: no zig on PATH. Conformance was not measured.")
    (let [r (report)]
      (is (= :zig (:tier r)))
      (is (:ok r) (str/join "\n" (tck/explain r))))))

(deftest every-law-runs-and-none-is-skipped
  (if-not toolchain?
    (println "SKIP tck tally: no zig on PATH.")
    (let [r (report)]
      (testing "every rung reaches its floor with nothing failed and nothing skipped"
        (doseq [[rung floor] passed-floor
                :let [{:keys [ran passed failed skipped]} (get-in r [:rungs rung])]]
          (is (>= passed floor) (str rung " passed " passed ", floor " floor))
          (is (= ran passed) (str rung " ran " ran " but passed " passed))
          (is (zero? failed) (str rung " failed " failed))
          (is (zero? skipped) (str rung " skipped " skipped))))
      (testing "the fixture supplies every input the kit reads, so no law is skipped"
        (is (empty? (:skips r))
            (str/join "\n" (map #(str (:law %) " " (:reason %) " " (:missing %)) (:skips r)))))
      (testing "the run covers the whole law set, so a new built-in law cannot go quiet"
        (is (= (count (tck/laws)) (count (:runs r))))))))
