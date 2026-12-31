;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-zig.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-zig.parse.zigast-cache-test
  "The helper cache: keyed on what the helper is built from, and an error is
   never cached. Stands in for zig through the dynamic vars, no toolchain."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-zig.parse.zigast :as zigast]))

(defn- harness
  "A probe answering whatever `state` holds, and a compiler that counts."
  []
  (let [state    (atom {:error :zigast/no-toolchain :reason "stub"})
        compiles (atom [])]
    {:state    state
     :compiles compiles
     :probe    (fn [] @state)
     :compile  (fn [_src k] (swap! compiles conj k) (str "/stub/" k "/ast"))}))

(deftest error-is-retried-and-key-change-rebuilds
  (let [{:keys [state compiles probe compile]} (harness)]
    (binding [zigast/*probe*        probe
              zigast/*compile*      compile
              zigast/*helper-cache* (atom {})
              zigast/*probe-cache*  (atom nil)
              zigast/*probe-ttl-ms* 0]
      (testing "no toolchain yet: an error, and nothing compiled"
        (is (= :zigast/no-toolchain (:error (zigast/helper))))
        (is (empty? @compiles)))

      (testing "toolchain appears: the error was not cached, so it builds"
        (reset! state {:src "src-a" :key "k1"})
        (is (= "/stub/k1/ast" (zigast/helper)))
        (is (= ["k1"] @compiles)))

      (testing "same key: served from the cache, no rebuild"
        (is (= "/stub/k1/ast" (zigast/helper)))
        (is (= ["k1"] @compiles)))

      (testing "changed key (new zig or edited ast.zig): rebuilds"
        (reset! state {:src "src-b" :key "k2"})
        (is (= "/stub/k2/ast" (zigast/helper)))
        (is (= ["k1" "k2"] @compiles))))))

(deftest failed-compile-is-not-cached
  (let [calls (atom 0)]
    (binding [zigast/*probe*        (fn [] {:src "s" :key "k"})
              zigast/*compile*      (fn [_ _]
                                      (if (= 1 (swap! calls inc))
                                        {:error :zigast/compile-failed :reason "stub"}
                                        "/stub/k/ast"))
              zigast/*helper-cache* (atom {})
              zigast/*probe-cache*  (atom nil)]
      (is (= :zigast/compile-failed (:error (zigast/helper))))
      (is (= "/stub/k/ast" (zigast/helper)))
      (is (= 2 @calls)))))

(deftest successful-probe-is-reused-within-ttl
  (let [probes  (atom 0)
        answer  (atom {:src "s" :key "k"})
        counted (fn [] (swap! probes inc) @answer)]
    (binding [zigast/*probe*        counted
              zigast/*compile*      (fn [_ k] (str "/stub/" k "/ast"))
              zigast/*helper-cache* (atom {})]
      (testing "within the TTL: two calls, one probe"
        (binding [zigast/*probe-cache*  (atom nil)
                  zigast/*probe-ttl-ms* 60000]
          (zigast/helper)
          (zigast/helper)
          (is (= 1 @probes))))

      (testing "TTL 0: every call probes again"
        (reset! probes 0)
        (binding [zigast/*probe-cache*  (atom nil)
                  zigast/*probe-ttl-ms* 0]
          (zigast/helper)
          (zigast/helper)
          (is (= 2 @probes))))

      (testing "an error probe is never reused, even within the TTL"
        (reset! probes 0)
        (reset! answer {:error :zigast/no-toolchain :reason "stub"})
        (binding [zigast/*probe-cache*  (atom nil)
                  zigast/*probe-ttl-ms* 60000]
          (is (= :zigast/no-toolchain (:error (zigast/helper))))
          (is (= :zigast/no-toolchain (:error (zigast/helper))))
          (is (= 2 @probes))
          (is (nil? @zigast/*probe-cache*)))))))
