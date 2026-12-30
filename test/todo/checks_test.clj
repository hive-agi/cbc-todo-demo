(ns todo.checks-test
  "The checks refuse what they must. Step 4b (the inductive machine
   certificates) refuses a tampered certificate through the kernel, the
   re-check answers :not-lowered instead of throwing, the stamps read their
   bound from todo.model, and building a backend creates no directory."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-domain.lower.ansatz :as lower-ansatz]
            [todo.checks :as checks]
            [todo.model :as model]
            [todo.prove :as prove]
            [todo.prove-machine :as prove-machine]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- kernel? [] (some? (prove/backend-over prove-machine/store)))

(deftest a-tampered-machine-certificate-is-refused
  (if-not (kernel?)
    (println "checks-test: the kernel is not on the classpath (-M:kernel:test); machine tamper cases skipped")
    (let [r (checks/machine-tamper-checks prove-machine/store)]
      (is (= :proven (:untampered r)) "the certificate itself still re-checks")
      (is (= :statement-changed (:stale-prop r)) "another obligation's statement")
      (is (= :artifact-missing (:deleted-artifact r)) "an artifact missing from the store")
      (is (= :artifact-hash-mismatch (:flipped-byte r)) "one flipped byte in the artifact")
      (is (checks/machine-tamper-ok? r))
      (testing "a 4b that skipped the kernel's re-check is caught"
        (with-redefs [prove/backend-over (fn [_] {:verify (constantly true)})]
          (is (not (checks/machine-tamper-ok? (checks/machine-tamper-checks prove-machine/store)))))))))

(deftest machine-tamper-ok?-demands-every-refusal
  (let [good {:untampered :proven :stale-prop :statement-changed
              :deleted-artifact :artifact-missing :flipped-byte :artifact-hash-mismatch}]
    (is (checks/machine-tamper-ok? good))
    (doseq [k [:stale-prop :deleted-artifact :flipped-byte]]
      (is (not (checks/machine-tamper-ok? (assoc good k :proven))) (name k))
      (is (not (checks/machine-tamper-ok? (dissoc good k))) (name k)))
    (is (not (checks/machine-tamper-ok? (assoc good :untampered :artifact-missing))))))

(deftest an-obligation-not-ready-to-lower-answers-not-lowered
  (let [never-verified {:verify (fn [_] (throw (ex-info "the kernel must not be reached" {})))}
        [_ o] (first (prove-machine/obligations))]
    (testing "an obligation not declared :ready-to-lower"
      (is (= :not-lowered (checks/certificate-verdict never-verified (assoc o :status :unsupported) {}))))
    (testing "an obligation whose lowering throws"
      (with-redefs [lower-ansatz/lower (fn [_] (throw (ex-info "lowering broke" {})))]
        (is (= :not-lowered (checks/certificate-verdict never-verified o {})))
        (is (= {:x :not-lowered} (checks/inductive-recheck never-verified {:x {}} {:x o}))))))
  (testing "a missing certificate is still :no-certificate"
    (is (= :no-certificate (checks/certificate-verdict {} (second (first (prove-machine/obligations))) nil)))))

(deftest a-certificate-names-the-invariants-it-assumes
  (let [[_ o] (first (filter (fn [[_ o]] (seq (:assumes o))) (prove-machine/obligations)))
        c (assoc (select-keys (lower-ansatz/lower o) checks/statement-keys) :assumes (:assumes o))
        kernel {:verify (constantly true)}]
    (is (= :proven (checks/certificate-verdict kernel o c)))
    (is (= :statement-changed (checks/certificate-verdict kernel o (dissoc c :assumes))))
    (is (= :statement-changed (checks/certificate-verdict kernel o (update c :assumes rest))))))

(deftest one-open-obligation-takes-the-proof-from-every-invariant-that-assumes-it
  (let [obligations (prove-machine/obligations)
        proven (update-vals obligations (constantly :proven))
        open (some (fn [[oid o]] (when (= :todo.machine/next-in-range (:invariant o)) oid)) obligations)
        established (fn [results]
                      (set (keep (fn [[label r]] (when (:established? r) label))
                                 (checks/inductive-by-invariant results obligations))))]
    (is (= (set (keys model/invariants)) (established proven)))
    (is (= #{} (established (assoc proven open :kernel-rejected))))))

(deftest the-stamps-read-the-bound-from-the-model
  (is (= {:ids (count model/slots) :next-max model/max-id} (checks/machine-bound)))
  (let [by-invariant (into {} (for [[label _] model/invariants] [label {:proven 1 :of 1 :established? true}]))]
    (with-redefs [checks/machine-bound (constantly {:ids 7 :next-max 8})]
      (let [text (str/join "\n" (#'checks/stamp-line true true by-invariant :R8))]
        (is (str/includes? text "7 id slots, :next in 1..8"))
        (is (str/includes? text "7-slot machine"))
        (is (str/includes? text "bound 7 ids"))
        (is (not (str/includes? text "3 id")) text)
        (is (str/includes? text "trusts hive-domain's lowering")))
      (is (str/includes? (str/join "\n" (#'checks/stamp-line true true by-invariant :R11)) "bound 7 ids")))))

(deftest a-backend-creates-no-directory
  (let [dir (io/file "target" (str "no-store-" (System/nanoTime)))]
    (prove/backend-over (.getPath dir))
    (is (not (.exists dir)))))
