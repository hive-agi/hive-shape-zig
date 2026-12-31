;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.parse.zigast
  "The `std.zig.Ast` host: an `IAstSource` backed by a compiled Zig helper.

   The helper's source ships in this library's resources and is compiled on
   first use into `~/.cache/hive-shape-zig`, keyed by that source AND the zig
   that compiled it (`hive-shape.lang.toolchain/helper-key`). Editing the
   helper or upgrading zig each invalidates the cache with nothing to bump.

   Every entry answers a VALUE. A missing toolchain, a failed compile and a
   helper that dies on a signal are all `{:error ...}` maps, never throws and
   never a silent empty answer: `hive-shape-go`'s indexer segfaulting mid-scan
   and still being reported as success is the failure this shape exists to
   prevent."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-zig.parse.port :as port]
            [hive-shape-zig.zigcmd :as zigcmd]
            [hive-shape.lang.toolchain :as toolchain])
  (:import [java.nio.file Files Path Paths]
           [java.nio.file.attribute FileAttribute]))

(def ^:private helper-resource "zigast/ast.zig")

(defn- helper-key
  "The cache key: the helper's source AND the zig that compiles it, so a
   toolchain upgrade rebuilds the helper instead of running the old binary."
  [src zig-version]
  (toolchain/helper-key [src] zig-version))

(defn- cache-dir ^Path []
  (Paths/get (System/getProperty "user.home")
             (into-array String [".cache" "hive-shape-zig"])))

(defn helper-source
  "The helper's Zig source, from this library's resources."
  []
  (some-> (io/resource helper-resource) slurp))

(defn- compile-helper
  "Compile `src` into the cache and answer its path, or an `{:error ...}` map."
  [src key]
  (let [dir (.resolve (cache-dir) ^String key)
        exe (.resolve dir "ast")]
    (if (Files/isExecutable exe)
      (str exe)
      (try
        (Files/createDirectories dir (make-array FileAttribute 0))
        (let [zig (.resolve dir "ast.zig")]
          (spit (.toFile zig) src)
          (let [{:keys [exit err]}
                (sh/sh (zigcmd/command) "build-exe" "ast.zig" "-O" "ReleaseFast"
                       :dir (.toFile dir))]
            (if (and (zero? exit) (Files/isExecutable exe))
              (str exe)
              {:error :zigast/compile-failed
               :reason (str/trim (or err "zig build-exe failed"))})))
        (catch Exception e
          {:error :zigast/compile-failed :reason (ex-message e)})))))

(defn probe
  "What the helper would be built from RIGHT NOW: `{:src :key}`, or an
   `{:error ...}` map when there is no zig or no helper source.

   One `zig version` per call. `helper` reuses a successful answer for
   `*probe-ttl-ms*`, so a toolchain installed or upgraded mid-process, or an
   edited ast.zig, is noticed within that window."
  []
  (if-let [v (zigcmd/version)]
    (if-let [src (helper-source)]
      {:src src :key (helper-key src v)}
      {:error :zigast/no-helper-source
       :reason (str "resource " helper-resource " is missing from the jar")})
    {:error :zigast/no-toolchain
     :reason "zig is not on PATH, so the Zig AST cannot be read"}))

(def ^:dynamic *probe*
  "The probe `helper` consults. Rebindable, so a test can stand in for zig."
  probe)

(def ^:dynamic *compile*
  "`(fn [src key] path-or-error)`. Rebindable, so a test can stand in for zig."
  compile-helper)

(def ^:dynamic *helper-cache*
  "Compiled helper paths by cache key. Only SUCCESSES are stored."
  (atom {}))

(def ^:dynamic *probe-ttl-ms*
  "How long a SUCCESSFUL probe is reused before `zig version` runs again.
   Short, so a toolchain upgrade is still noticed; non-zero, so a scan over
   many files does not spawn one zig process per file. 0 disables reuse."
  30000)

(def ^:dynamic *probe-cache*
  "The last successful probe, as `{:at epoch-ms :value probe}`, or nil."
  (atom nil))

(defn- cached-probe
  "`(*probe*)`, reusing a successful answer for `*probe-ttl-ms*`. An error
   answer is never stored, so a missing zig is re-probed on the next call."
  []
  (let [now (System/currentTimeMillis)
        {:keys [at value]} @*probe-cache*]
    (if (and value (< (- now at) *probe-ttl-ms*))
      value
      (let [p (*probe*)]
        (if (:error p)
          (reset! *probe-cache* nil)
          (reset! *probe-cache* {:at now :value p}))
        p))))

(defn helper
  "The compiled helper's path, or an `{:error ...}` map.

   Cached on the probe's key (helper source + zig version), so the compile
   happens once per process per helper version and toolchain. An error is
   never cached: a missing zig or a failed compile is retried on the next
   call, and a changed key builds a new helper. The probe itself is reused
   for `*probe-ttl-ms*` when it succeeded."
  []
  (let [p (cached-probe)]
    (if (:error p)
      p
      (let [k (:key p)]
        (or (get @*helper-cache* k)
            (let [r (*compile* (:src p) k)]
              (when (string? r)
                (swap! *helper-cache* assoc k r))
              r))))))

(defn- run
  "Run the helper with `args` and read its answer as EDN.

   A non-zero exit, an empty answer or unreadable EDN are all values. The
   helper is a subprocess: it can be killed by a signal, and the caller must
   be able to tell that from an empty module."
  [args]
  (let [h (helper)]
    (if (map? h)
      h
      (try
        (let [{:keys [exit out err]} (apply sh/sh h args)]
          (cond
            (and (not (zero? exit)) (str/blank? out))
            {:error :zigast/helper-failed
             :reason (str "exit " exit ": " (str/trim (or err "")))}

            (str/blank? out)
            {:error :zigast/empty-answer
             :reason "the helper exited without writing an answer"}

            :else
            (try (edn/read-string out)
                 (catch Exception e
                   {:error :zigast/unreadable-answer :reason (ex-message e)}))))
        (catch Exception e
          {:error :zigast/helper-failed :reason (ex-message e)})))))

(defn- with-temp-file
  "Write `source` to a temporary .zig file and call `f` with its path."
  [source f]
  (let [dir (Files/createTempDirectory "hive-shape-zig" (make-array FileAttribute 0))
        file (.resolve dir "snippet.zig")]
    (try
      (spit (.toFile file) source)
      (f (str file))
      (finally
        (try (Files/deleteIfExists file) (Files/deleteIfExists dir)
             (catch Exception _ nil))))))

(defrecord ZigAstHost []
  port/IAstSource
  (available? [_]
    (let [a (run ["-probe"])]
      (boolean (and (map? a) (:available? a)))))
  (ast-of [_ source]
    (with-temp-file source (fn [path] (run ["parse" path])))))

(def host
  "The default host. A value, so a caller can substitute another."
  (->ZigAstHost))

(defn index-module
  "Index `root`, answering the helper's raw EDN or an `{:error ...}` map."
  [root]
  (run ["index" (str root)]))

(defn refs-of
  "Every site of `id` under `root`."
  [root id]
  (run ["refs" (str root) (str id)]))
