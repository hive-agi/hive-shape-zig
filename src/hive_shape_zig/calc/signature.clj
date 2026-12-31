(ns hive-shape-zig.calc.signature
  "Zig type spellings and function headers, as pure CALCULATIONS.

   Text in, data out: no file, subprocess, clock or registry. The type table
   is DATA, so what a Zig type means to hive-shape's kernel is readable
   without reading a function.

   The input is a declaration's own `:src` text, which the Zig tier's
   `:parse` carries verbatim because it promotes declarations with
   `:structured?` false.

   Indices here are 0-based character offsets inside one declaration's text.
   Nothing in this namespace addresses a source LINE."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def type-spellings
  "Zig type spelling -> the malli schema form it maps to.

   Signed and comptime integers are `:int`. Unsigned integers are
   `[:int {:min 0}]`, which the kernel reads as definitionally Nat. Byte
   slices are `:string`. A spelling ABSENT from this table has no kernel
   type: `schema-for` answers `:any` for it and the caller names it as
   unmapped. `void` is deliberately absent, so a void function refuses with
   a named reason instead of claiming a total contract.

   Arbitrary-width integers (`u1`, `i7`) and every composite spelling are
   outside v1 and are therefore unmapped."
  (merge (zipmap ["i8" "i16" "i32" "i64" "i128" "isize" "comptime_int"]
                 (repeat :int))
         (zipmap ["u8" "u16" "u32" "u64" "u128" "usize"]
                 (repeat [:int {:min 0}]))
         (zipmap ["f16" "f32" "f64" "f128"]
                 (repeat :double))
         (zipmap ["[]const u8" "[]u8"]
                 (repeat :string))
         {"bool" :boolean}))

(defn normalize-spelling
  "`s` with every whitespace run collapsed to one space, trimmed."
  [s]
  (str/trim (str/replace (str s) #"\s+" " ")))

(defn mapped?
  "True iff `spelling` has a kernel type in `type-spellings`."
  [spelling]
  (contains? type-spellings (normalize-spelling spelling)))

(defn schema-for
  "`spelling` -> its malli schema form, `:any` when the table has none."
  [spelling]
  (get type-spellings (normalize-spelling spelling) :any))

(def ^:private openers #{\( \[ \{})
(def ^:private closers #{\) \] \}})

(defn depth-map
  "A vector as long as `s`: at each index, the BRACKET DEPTH there, or -1 for
   a character inside a string or character literal. Pure.

   An opening bracket carries the depth OUTSIDE it and its closer carries the
   same number, so the two ends of one pair read alike. `()`, `[]` and `{}`
   all count, because a Zig parameter list nests all three."
  [s]
  (let [^String s (str s)
        n (.length s)]
    (loop [j 0 d 0 in-str false in-chr false esc false acc (transient [])]
      (if (>= j n)
        (persistent! acc)
        (let [c (.charAt s j)]
          (cond
            esc (recur (inc j) d in-str in-chr false (conj! acc -1))
            (and (or in-str in-chr) (= c \\)) (recur (inc j) d in-str in-chr true (conj! acc -1))
            in-str (recur (inc j) d (not= c \") false false (conj! acc -1))
            in-chr (recur (inc j) d false (not= c \') false (conj! acc -1))
            (= c \") (recur (inc j) d true false false (conj! acc -1))
            (= c \') (recur (inc j) d false true false (conj! acc -1))
            (openers c) (recur (inc j) (inc d) false false false (conj! acc d))
            (closers c) (recur (inc j) (dec d) false false false (conj! acc (dec d)))
            :else (recur (inc j) d false false false (conj! acc d))))))))

(defn matching
  "Index of the bracket closing the opener at `i` in `s`, or nil. Pure."
  [s i]
  (let [s (str s)
        dm (depth-map s)
        d (nth dm i -1)]
    (when (and (nat-int? d) (openers (nth s i nil)))
      (first (for [j (range (inc i) (count s))
                   :when (and (= d (nth dm j)) (closers (nth s j)))]
               j)))))

(defn top-level-match
  "Index of the first match of `re` in `s` at bracket depth zero and outside
   any literal, or nil. Pure."
  [s re]
  (let [s (str s)
        dm (depth-map s)
        mt (re-matcher re s)]
    (loop []
      (when (.find mt)
        (let [i (.start mt)]
          (if (zero? (nth dm i -1)) i (recur)))))))

(defn split-top-level
  "`s` split on the commas at bracket depth zero and outside any literal.
   Blank input is NO parts, not one blank part. Pure."
  [s]
  (let [s (str s)]
    (if (str/blank? s)
      []
      (let [dm (depth-map s)
            n (count s)]
        (loop [i 0 start 0 acc []]
          (cond
            (>= i n) (conj acc (subs s start))
            (and (= \, (nth s i)) (zero? (nth dm i -1)))
            (recur (inc i) (inc i) (conj acc (subs s start i)))
            :else (recur (inc i) start acc)))))))

(def ^:private header-re
  #"(?s)^\s*(?:pub\s+)?(?:extern\s+(?:\"[^\"]*\"\s+)?|export\s+|inline\s+|noinline\s+)*fn\s+([A-Za-z_][A-Za-z0-9_]*)\s*\(")

(def ^:private identifier-re #"^[A-Za-z_][A-Za-z0-9_]*$")

(defn- read-param
  "One parameter text -> `{:name s :type s}`, or nil when it names neither."
  [t]
  (let [t (str/replace (str/trim t) #"^(?:comptime|noalias)\s+" "")
        i (str/index-of t ":")]
    (when (and i (pos? i))
      (let [nm (str/trim (subs t 0 i))]
        (when (re-find identifier-re nm)
          {:name nm :type (normalize-spelling (subs t (inc i)))})))))

(defn read-signature
  "A declaration's `:src` -> `{:name s :params [{:name s :type s}] :ret s}`,
   or nil. Pure and total.

   nil when the text is not a Zig function declaration, or is one whose
   parameters this reader cannot all name. `pub`, `extern`, `export`,
   `inline` and `noinline` prefixes are accepted; the return type is the text
   between the parameter list and the body's opening brace."
  [src]
  (let [s (str src)
        mt (re-matcher header-re s)]
    (when (.find mt)
      (let [open (dec (.end mt))
            close (matching s open)]
        (when close
          (let [texts (split-top-level (subs s (inc open) close))
                params (keep read-param texts)
                tail (subs s (inc close))
                brace (top-level-match tail #"\{")
                ret (normalize-spelling
                     (str/replace (if brace (subs tail 0 brace) tail) #";\s*$" ""))]
            (when (and (= (count params) (count texts)) (seq ret))
              {:name (.group mt 1) :params (vec params) :ret ret})))))))

(defn body-text
  "The text between a function declaration's outermost braces, or nil. Pure."
  [src]
  (let [s (str src)]
    (when-let [i (top-level-match s #"\{")]
      (when-let [j (matching s i)]
        (subs s (inc i) j)))))

(m/=> normalize-spelling [:=> [:cat :any] :string])
(m/=> mapped? [:=> [:cat :any] :boolean])
(m/=> schema-for [:=> [:cat :any] :any])
(m/=> depth-map [:=> [:cat :any] [:vector :int]])
(m/=> matching [:=> [:cat :any :int] [:maybe :int]])
(m/=> top-level-match [:=> [:cat :any :any] [:maybe :int]])
(m/=> split-top-level [:=> [:cat :any] [:vector :string]])
(m/=> read-signature [:=> [:cat :any] [:maybe :map]])
(m/=> body-text [:=> [:cat :any] [:maybe :string]])
