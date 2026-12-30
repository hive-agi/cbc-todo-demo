(ns todo.refusal-test
  "The build refuses wrong code. Each case expands `defdecision`'s
   expansion (hive-domain.refine.lower) on a deliberately broken input and
   expects the typed refusal, the failed side condition and a counterexample
   that really falsifies it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-domain.evidence]
            [hive-domain.examples.refine :as rf]
            [hive-domain.expr :as expr]
            [todo.refined :as refined]
            [todo.trees :as trees]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- refusal [id overrides]
  (try (refined/expansion 'broken id overrides) nil
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defn- falsifies? [triple options {:keys [obligation counterexample]}]
  (let [c (first (filter #(= obligation (:id %)) (rf/side-conditions triple options)))]
    (false? (boolean (expr/evaluate (:expression c) counterexample)))))

(deftest every-decision-compiles-at-proven
  (doseq [id (keys trees/decisions)]
    (testing (name id)
      (is (some? (:form (refined/expansion (symbol (name id)) id)))))))

(deftest a-negated-guard-does-not-compile
  (let [{:keys [triple options]} (trees/decision :toggled)
        broken (assoc-in triple [:stmt 1 0] [:not [:= [:var :k] :open]])
        data (refusal :toggled {:triple broken})]
    (is (= :refine-lower/refuted (:reason data)) (pr-str data))
    (is (= :refine/s.coverage (:obligation data)) "the failed side condition is named")
    (is (= {:k :open} (:counterexample data)) "with the state no guard covers")
    (is (falsifies? broken options data))))

(deftest a-swapped-branch-does-not-compile
  (let [{:keys [triple options]} (trees/decision :title-class)
        broken (assoc-in triple [:stmt 1 1] [:assign {:class :ok}])
        data (refusal :title-class {:triple broken})]
    (is (= :refine-lower/refuted (:reason data)))
    (is (= :refine/s.1.assign (:obligation data)))
    (is (= {:len 0} (:counterexample data)) "an empty title would be accepted")
    (is (falsifies? broken options data))))

(deftest a-changed-requirement-refuses-the-old-code
  ;; R2 says 120 characters instead of 200; the program still says 200.
  (let [{:keys [triple options]} (trees/decision :title-class)
        changed (update triple :post
                        (fn [post] (clojure.walk/postwalk-replace {trees/max-title 120} post)))
        data (refusal :title-class {:triple changed})]
    (is (= :refine-lower/refuted (:reason data)))
    (is (= 121 (get-in data [:counterexample :len])) "the first length the old code accepts")
    (is (falsifies? changed options data))))

(deftest a-tree-without-its-proof-does-not-compile-at-proven
  (testing "no bundle: every stamp is :unproven"
    (is (= :refine-lower/obligation-below-stamp (:reason (refusal :shown {:bundle nil})))))
  (testing "the bundle of ANOTHER tree: its spec hash differs, so it is stale"
    (is (= :refine-lower/stamps-stale
           (:reason (refusal :shown {:bundle (refined/bundle-of (trees/decision :toggled))})))))
  (testing "the OWN bundle after a correct edit of the tree: stale until re-proven"
    (let [d (trees/decision :toggled)
          swapped (update-in (:triple d) [:stmt] (fn [[tag a b]] [tag b a]))
          edited (assoc-in d [:triple] swapped)
          hash-of #(hive-domain.evidence/sha256
                    (hive-domain.evidence/canonical-form
                     (dissoc % :requirements :id :domain :values :evidence-file :options)))]
      (is (not= (hash-of d) (hash-of edited)) "the edit changes the decision")
      (is (= :refine-lower/stamps-stale
             (:reason (refusal :toggled {:triple swapped
                                         :domain (assoc (:domain d) :domain/version
                                                        (hash-of edited))})))
          "the committed bundle of :toggled does not cover the edited tree"))))
