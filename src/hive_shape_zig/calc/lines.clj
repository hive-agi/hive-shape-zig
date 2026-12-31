;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.calc.lines
  "Line and brace arithmetic over Zig source. Pure CALCULATIONS: text and
   numbers in, text and numbers out, no file, subprocess, clock or registry.

   Extracted from `hive-shape-zig.edit`, where these were private. PUBLIC
   here on purpose: the mutation arm of a trifecta rebinds a var root, so a
   private fn cannot be a subject and the whole stratum was untestable at that
   level.

   Lines are 1-based and INCLUSIVE at both ends, matching hive-shape's
   `{:start-line n :end-line n}` extent."
  (:require [clojure.string :as str]))

(def ^:const separator-lines
  "How many blank lines `zig fmt` leaves between top-level declarations."
  1)

(defn split-lines*
  "`s` -> its lines, KEEPING a trailing empty line, which
   `clojure.string/split-lines` drops."
  [s]
  (str/split (str s) #"\n" -1))

(defn line-count
  "How many lines `s` has, under `split-lines*`."
  [s]
  (count (split-lines* s)))

(defn depth-delta
  "Net brace depth contributed by `line`, ignoring braces inside string
   literals and line comments.

   Zig has NO block comment, so a line comment runs to end of line and there
   is no multi-line comment state to carry. That absence is why this can be a
   fold over one line at a time rather than a tokenizer over the file."
  [line]
  (loop [cs (seq (str line)), in-str? false, esc? false, d 0]
    (if-not cs
      d
      (let [c (first cs), r (next cs)]
        (cond
          esc? (recur r in-str? false d)
          (and in-str? (= c \\)) (recur r true true d)
          (= c \") (recur r (not in-str?) false d)
          in-str? (recur r true false d)
          (and (= c \/) (= (second cs) \/)) d
          (= c \{) (recur r false false (inc d))
          (= c \}) (recur r false false (dec d))
          :else (recur r false false d))))))

(defn terminated?
  "True when `line`'s code ends in one of Zig's two declaration terminators.

   `;` or `}`, and nothing else: those are the only two a top-level Zig
   declaration can end with."
  [line]
  (let [t (str/trimr (str line))]
    (or (str/ends-with? t ";") (str/ends-with? t "}"))))

(defn slice
  "Lines `[start, end]` of `s`, 1-based inclusive, joined back.
   Out-of-range coordinates CLAMP; never throws."
  [s start end]
  (let [ls (split-lines* s)
        n (count ls)]
    (if (or (< end 1) (> start n) (> start end))
      ""
      (str/join "\n" (subvec (vec ls) (max 0 (dec start)) (min n end))))))

(defn splice
  "`s` with lines `[start, end]` replaced by `replacement`.

   nil DELETES the range; the empty string replaces it with ONE empty line.
   The two are different answers and must not be conflated: `(seq \"\")` is
   nil, so testing truthiness here silently turns a replace into a delete."
  [s start end replacement]
  (let [ls (vec (split-lines* s))
        n (count ls)
        a (max 0 (dec start))
        b (min n end)
        head (subvec ls 0 (min a n))
        tail (subvec ls (max a b) n)
        mid (when (some? replacement) (split-lines* replacement))]
    (str/join "\n" (concat head mid tail))))

(defn blank-line?
  "True when line `n` of `s` exists and holds only whitespace."
  [s n]
  (let [ls (split-lines* s)]
    (and (pos? n) (<= n (count ls)) (str/blank? (nth ls (dec n))))))

(defn with-separator
  "Widen `[start, end]` over ONE adjacent blank line, forward first, then
   backward.

   Without it a delete leaves two consecutive blank lines where there was one,
   `zig fmt` collapses them, and the tier's own `verify` then refuses the
   tier's own edit."
  [s start end]
  (cond
    (blank-line? s (inc end)) [start (inc end)]
    (blank-line? s (dec start)) [(dec start) end]
    :else [start end]))

(defn contains-extent?
  "True when `[start, end]` is a real, in-range extent of `s`."
  [s start end]
  (let [n (line-count s)]
    (and (pos-int? start) (pos-int? end) (<= start end) (<= end n))))

(defn declaration-end
  "The 1-based line at which the declaration starting at `start` ends, or nil.

   The first line at which brace depth has returned to zero AND the code ends
   in a terminator. Exact over `zig fmt`-clean source; nil when the source
   runs out with the declaration still open."
  [s start]
  (let [ls (split-lines* s)
        n (count ls)]
    (when (and (pos-int? start) (<= start n))
      (loop [i (dec start), d 0]
        (when (< i n)
          (let [text (nth ls i)
                d' (+ d (depth-delta text))]
            (if (and (<= d' 0) (terminated? text))
              (inc i)
              (recur (inc i) d'))))))))
