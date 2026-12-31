(ns hive-shape-zig.calc.body
  "The Zig statement fragment hive-shape's kernel can carry, read as a form.

   Pure CALCULATIONS: a function body's text in, a Clojure form out, or a
   refusal naming the construct that stopped the read. Never a partial form,
   because a body half-lowered is a body silently misdescribed.

   The fragment v1 is exactly three shapes:

     return <expr>;
     if (<expr>) { return <expr>; } else { return <expr>; }
     return if (<expr>) <expr> else <expr>;

   nested at will, with the expression algebra read by
   `hive-shape.lang.evidence.infix`. That reader is FAITHFUL: `>` reads as
   `>` and `!=` as `!=`. Whether the kernel accepts a head is
   `hive-shape.lang.evidence.kernel`'s judgement, and nothing here
   anticipates it."
  (:require [clojure.string :as str]
            [hive-shape-zig.calc.signature :as sig]
            [hive-shape.lang.evidence.infix :as infix]
            [malli.core :as m]))

(declare read-body)

(defn- refuse
  "A refusal naming `construct`, optionally carrying the reader's `cause`."
  ([construct] {:error :unsupported-construct :construct construct})
  ([construct cause] {:error :unsupported-construct :construct construct :cause cause}))

(defn- construct-of
  "The leading word of `t`, which is what a refusal names."
  [t]
  (or (re-find #"^[^\s(){};]+" (str/trim t)) "statement"))

(defn- read-expr
  "One expression text -> `{:form f}` or a refusal. A `if (c) x else y`
   conditional expression is read here; everything else is infix."
  [text]
  (let [t (str/trim (str text))]
    (cond
      (str/blank? t) (refuse "empty-expression")

      (re-find #"(?s)^if\s*\(" t)
      (let [open (str/index-of t "(")
            close (sig/matching t open)
            tail (when close (str/trim (subs t (inc close))))
            e (when tail (sig/top-level-match tail #"\belse\b"))]
        (if-not (and close e)
          (refuse "conditional-expression")
          (let [parts [(read-expr (subs t (inc open) close))
                       (read-expr (subs tail 0 e))
                       (read-expr (subs tail (+ e 4)))]]
            (or (first (filter :error parts))
                {:form (apply list 'if (map :form parts))}))))

      :else
      (let [r (infix/read-expr t)]
        (if (:error r) (refuse (construct-of t) (:error r)) r)))))

(defn- read-return
  "A `return <expr>;` statement text -> `{:form f}` or a refusal."
  [t]
  (let [rest-t (str/trim (subs t (count "return")))]
    (cond
      (not (str/ends-with? rest-t ";")) (refuse "unterminated-return")
      :else
      (let [e (str/trim (subs rest-t 0 (dec (count rest-t))))]
        (cond
          (str/blank? e) (refuse "bare-return")
          (sig/top-level-match e #";") (refuse "multiple-statements")
          :else (read-expr e))))))

(defn- read-if-block
  "An `if (c) { .. } else { .. }` statement text -> `{:form f}` or a refusal."
  [t]
  (let [open (str/index-of t "(")
        close (sig/matching t open)
        after (when close (str/trim (subs t (inc close))))
        then-end (when (and after (str/starts-with? after "{")) (sig/matching after 0))
        tail (when then-end (str/trim (subs after (inc then-end))))
        else-t (when (and tail (re-find #"(?s)^else\b" tail)) (str/trim (subs tail (count "else"))))
        else-end (when (and else-t (str/starts-with? else-t "{")) (sig/matching else-t 0))]
    (cond
      (nil? close) (refuse "if")
      (nil? then-end) (refuse "if-without-block")
      (nil? tail) (refuse "if")
      (nil? else-t) (refuse "if-without-else")
      (nil? else-end) (refuse "else-if")
      (not (str/blank? (subs else-t (inc else-end)))) (refuse "trailing-statement")
      :else
      (let [parts [(read-expr (subs t (inc open) close))
                   (read-body (subs after 1 then-end))
                   (read-body (subs else-t 1 else-end))]]
        (or (first (filter :error parts))
            {:form (apply list 'if (map :form parts))})))))

(defn read-body
  "Body text -> `{:form f}`, or `{:error :unsupported-construct :construct s}`.
   Pure and total.

   The body must be ONE statement of the fragment. A loop, an assignment, a
   `try`, a call of anything but the declaration's own name, or a second
   statement, is a refusal naming what it saw."
  [text]
  (let [t (str/trim (str text))]
    (cond
      (str/blank? t) (refuse "empty-body")
      (re-find #"(?s)^return\b" t) (read-return t)
      (re-find #"(?s)^if\s*\(" t) (read-if-block t)
      :else (refuse (construct-of t)))))

(m/=> read-body [:=> [:cat :any] :map])
