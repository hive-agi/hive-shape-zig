(ns parse-probe
  "What the parse tier actually achieves on a real corpus, in three numbers
   that answer three different questions.

       SRC FIDELITY   does the parsed file carry the file's own bytes?
       ROUND TRIP     does (render . parse) return the source it was given?
       STRUCTURED     how many declarations are modelled as FORM DATA rather
                      than carried as text?

   Reporting only the first two would be a lie by omission. A tier can be
   perfectly byte-faithful and structurally empty at the same time, and a
   consumer that wants to REWRITE a declaration cares only about the third.
   Go's tier reports the same triple for the same reason.

   Run:  clojure -M:test:no-runner dev/parse_probe.clj [roots...]
   Default root: ClojureWasm, the corpus this tier was built for."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-zig.parse :as parse]
            [hive-shape-zig.render :as render]
            [hive-shape-zig.schema :as schema]))

(def default-roots ["/home/charlie/PP/ClojureWasm/src"])

(defn- artifact?
  "Build output rather than authored source."
  [^java.io.File f]
  (let [p (.getPath f)]
    (or (str/includes? p "/.zig-cache/")
        (str/includes? p "/zig-out/")
        (str/includes? p "/zig-pkg/")
        (str/includes? p "/.claude/")
        (str/includes? p "/.dev/"))))

(defn- zig-files [root]
  (->> (file-seq (io/file root))
       (filter #(.isFile ^java.io.File %))
       (remove artifact?)
       (filter #(str/ends-with? (.getName ^java.io.File %) ".zig"))))

(defn- measure-file [^java.io.File f]
  (let [src (slurp f)
        parsed (parse/parse src)]
    (if (:error parsed)
      {:unparsed 1 :reason (:error parsed)}
      (let [decls (:decls parsed)
            structured (count (filter :structured? decls))
            modelled (count (remove #(= :zig/unknown (:kind %)) decls))]
        {:files 1
         :decls (count decls)
         :src-faithful (if (= src (:src parsed)) 1 0)
         :round-trip (if (= src (render/render-file parsed)) 1 0)
         :structured structured
         :kind-known modelled}))))

(defn- pct [n d] (if (zero? d) 0.0 (* 100.0 (/ (double n) d))))

(defn -main [& roots]
  (let [roots (or (seq roots) default-roots)
        files (mapcat zig-files roots)
        _ (println (format "probing %d .zig files under %s" (count files) (pr-str (vec roots))))
        results (map measure-file files)
        t (apply merge-with + {:files 0 :decls 0 :src-faithful 0 :round-trip 0
                               :structured 0 :kind-known 0 :unparsed 0}
                 (map #(dissoc % :reason) results))]
    (println)
    (println (format "  files parsed        %d   (%d did not parse)" (:files t) (:unparsed t)))
    (println (format "  declarations        %d" (:decls t)))
    (println)
    (println (format "  SRC FIDELITY        %6.2f%%   %d/%d files carry their own bytes"
                     (pct (:src-faithful t) (:files t)) (:src-faithful t) (:files t)))
    (println (format "  ROUND TRIP          %6.2f%%   %d/%d files survive render . parse"
                     (pct (:round-trip t) (:files t)) (:round-trip t) (:files t)))
    (println (format "  KIND KNOWN          %6.2f%%   %d/%d declarations map to a kind"
                     (pct (:kind-known t) (:decls t)) (:kind-known t) (:decls t)))
    (println (format "  STRUCTURED          %6.2f%%   %d/%d declarations are form data"
                     (pct (:structured t) (:decls t)) (:structured t) (:decls t)))
    (println)
    (println (format "  vocabulary          %d Node.Tags declared, %d unmapped"
                     (count (schema/declared-tags)) (count (schema/unmapped-tags))))
    (println)
    (println "  STRUCTURED is the number to raise. The other three being high means")
    (println "  an edit never loses bytes; it does not mean a rewrite can address a")
    (println "  declaration's parts.")))

(-main)
