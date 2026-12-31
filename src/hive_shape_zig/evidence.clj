(ns hive-shape-zig.evidence
  "The Zig tier's `:evidence` entries: what a declaration's TYPES and BODY are.

   `contract` answers the declaration's own signature as ONE malli function
   schema; `lower` answers its body in hive-shape's Clojure-shaped kernel
   surface. Both are pure, total, and read the declaration's `:src` text,
   because the Zig tier's `:parse` promotes declarations with `:structured?`
   false.

   Neither judges provability. `hive-shape.lang.evidence` derives
   `provable?` and `lift` over the pair, against the kernel's own vocabulary."
  (:require [hive-shape-zig.calc.body :as body]
            [hive-shape-zig.calc.signature :as sig]
            [malli.core :as m]))

(defn contract
  "`decl`'s own signature as one malli function schema, or nil.

   nil when `decl` is not a Zig function declaration this reader can name
   every parameter of: a `const x = @import(..)`, a struct, an unreadable
   header. A type spelling outside
   `hive-shape-zig.calc.signature/type-spellings` becomes `:any` in
   `:schema` AND is named in `:unmapped`, `void` among them."
  ([decl] (contract decl nil))
  ([decl _opts]
   (when-let [{:keys [params ret]} (sig/read-signature (:src decl))]
     (let [spelled (conj (mapv :type params) ret)
           mapped (mapv sig/schema-for spelled)]
       {:schema   [:=> (into [:cat] (pop mapped)) (peek mapped)]
        :unmapped (vec (remove sig/mapped? spelled))
        :arity    (count params)}))))

(defn lower
  "`decl`'s body in the kernel surface, or `{:error ...}`.

   The fragment is `return <expr>;`, `if (c) { return x; } else { return y; }`
   and `return if (c) x else y;`, nested, with a call of the declaration's own
   name for recursion. Anything else answers `{:error :unsupported-construct
   :construct ...}` and never a partial form."
  ([decl] (lower decl nil))
  ([decl _opts]
   (let [signature (sig/read-signature (:src decl))
         text (sig/body-text (:src decl))]
     (cond
       (nil? signature) {:error :no-signature}
       (nil? text) {:error :no-body}
       :else
       (let [r (body/read-body text)]
         (if (:error r)
           r
           {:name   (symbol (:name signature))
            :params (mapv (comp symbol :name) (:params signature))
            :body   (:form r)}))))))

(m/=> contract [:function
                [:=> [:cat :map] [:maybe :map]]
                [:=> [:cat :map :any] [:maybe :map]]])
(m/=> lower [:function
             [:=> [:cat :map] :map]
             [:=> [:cat :map :any] :map]])
