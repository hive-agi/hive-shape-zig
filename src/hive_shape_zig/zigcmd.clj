;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.zigcmd
  "Where the `zig` executable is. One answer, used by both callers.

   `zig` is this tier's formatter AND its compiler: `zig fmt` is the oracle,
   and the same binary builds the `std.zig.Ast` helper. So there is one tool
   to resolve, not two, and resolving it in one place is what keeps the two
   call sites from disagreeing about which zig they are using.

   Resolution is `hive-shape.lang.toolchain`'s: config.edn first, then the env
   var, then this tier's deriver, then PATH. Zig is very often unpacked into a
   versioned directory under the user's home rather than installed, which is
   exactly the case a bare PATH lookup misses."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape.lang.toolchain :as toolchain]))

(def ^:const tool :zig)

(def ^:const env-var
  "Honoured below config.edn. A machine may set it; an operator configures it."
  "HIVE_SHAPE_ZIG")

(defn- versioned-under
  "Every `<dir>/*/zig` that exists, newest name first.

   Zig releases unpack as `zig-linux-x86_64-0.16.0/zig`, so the version is a
   directory name and there is no stable path to hard-code."
  [dir]
  (let [d (io/file dir)]
    (when (.isDirectory d)
      (->> (.listFiles d)
           (filter #(.isDirectory ^java.io.File %))
           (sort-by #(.getName ^java.io.File %))
           reverse
           (map #(str (.getAbsolutePath ^java.io.File %) "/zig"))))))

(defn- zig-candidates
  []
  (let [home (System/getProperty "user.home")]
    (concat [(str home "/.local/bin/zig")
             "/usr/local/bin/zig"]
            (versioned-under (str home "/.local/share/zig"))
            (versioned-under (str home "/zig"))
            (versioned-under (str home "/.zvm")))))

(defn derive-zig
  "Find zig without being told. nil when it is genuinely absent."
  []
  (toolchain/first-executable (zig-candidates)))

(toolchain/register-deriver! tool derive-zig)

(defn resolution
  "Which rung decided, and what it chose: `{:binary :source :executable?}`."
  []
  (toolchain/resolve-binary tool {:env env-var :default "zig"}))

(defn command
  "The zig executable to run."
  []
  (:binary (resolution)))

(defn persist!
  "Record a DERIVED zig path in config.edn, so the next process is told rather
   than searching."
  []
  (toolchain/persist! tool {:env env-var :default "zig"}))

(defn available?
  "True iff zig can run right now. Never throws."
  []
  (try (zero? (:exit (sh/sh (command) "version")))
       (catch java.io.IOException _ false)
       (catch Exception _ false)))

(defn version
  "The zig version string, or nil."
  []
  (try
    (let [{:keys [exit out]} (sh/sh (command) "version")]
      (when (zero? exit) (str/trim out)))
    (catch Exception _ nil)))
