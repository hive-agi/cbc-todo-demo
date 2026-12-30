(ns todo.core-test
  "The shell of todo.core against an oracle written without the core.

   The generated decisions are proven; the shell that applies them to the map
   of todos is handwritten. These tests state R4, R6, R7, R9 and R10 directly
   over the map (plain predicates on :done? and the key set, no call of
   `shown`, `visible` or `step` in the oracle) and check them on every state
   reached by seeded random traces. Stamp: tested (sampled states)."
  (:require [clojure.test :refer [deftest is testing]]
            [todo.core :as core]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def seed 1210)

(defn- titles [^java.util.Random rnd]
  (let [ts ["milk" "  call mom " "" "   " (apply str (repeat 201 "x")) "ünï"]]
    (nth ts (.nextInt rnd (count ts)))))

(defn- random-command [^java.util.Random rnd state]
  (let [ids (vec (keys (:todos state)))
        id (if (and (seq ids) (< (.nextInt rnd 10) 8))
             (nth ids (.nextInt rnd (count ids)))
             (+ (:next-id state) (.nextInt rnd 3)))]
    (case (.nextInt rnd 4)
      0 {:op :add :title (titles rnd)}
      1 {:op :toggle :id id}
      2 {:op :rename :id id :title (titles rnd)}
      3 {:op :delete :id id})))

(def states
  "Every distinct state on 100 seeded traces of 40 commands from (init) (415
   with seed 1210)."
  (let [rnd (java.util.Random. seed)]
    (vec (distinct
          (for [_ (range 100)
                s (reductions (fn [s _] (:state (core/step s (random-command rnd s))))
                              (core/init) (range 40))]
            s)))))

(defn- oracle-visible [state which]
  (let [keep? (case which :all (constantly true) :open (complement :done?) :done :done?)]
    (vec (sort-by :id (filter keep? (vals (:todos state)))))))

(defn- absent-ids [state] [0 -1 (:next-id state) (+ 7 (:next-id state)) 999])

(deftest the-states-cover-the-interesting-cases
  (is (< 400 (count states)))
  (is (some #(some :done? (vals (:todos %))) states))
  (is (some #(< 2 (count (:todos %))) states)))

(deftest R4-an-unknown-id-is-refused-and-changes-nothing
  (doseq [s states id (absent-ids s)
          cmd [{:op :toggle :id id} {:op :delete :id id} {:op :rename :id id :title "ok"}]]
    (let [{:keys [state result]} (core/step s cmd)]
      (is (= {:refused :unknown-id} result))
      (is (identical? s state) (pr-str cmd)))))

(deftest R6-toggling-twice-gives-back-the-state
  (testing "the generated toggled-twice"
    (is (= :open (core/toggled-twice :open)))
    (is (= :done (core/toggled-twice :done))))
  (testing "two toggle commands through the shell"
    (doseq [s states id (keys (:todos s))]
      (let [once (:state (core/step s {:op :toggle :id id}))
            twice (:state (core/step once {:op :toggle :id id}))]
        (is (not= (get-in s [:todos id :done?]) (get-in once [:todos id :done?])))
        (is (= s twice))))))

(deftest R7-the-filter-shows-exactly-the-matching-todos
  (doseq [s states which [:all :open :done]]
    (is (= (oracle-visible s which) (core/visible s which)))))

(deftest R9-delete-removes-exactly-the-named-todo
  (doseq [s states id (keys (:todos s))]
    (let [{:keys [state result]} (core/step s {:op :delete :id id})]
      (is (= {:ok true :id id} result))
      (is (= (dissoc (:todos s) id) (:todos state)))
      (is (= (:next-id s) (:next-id state))))))

(deftest R10-the-open-count-is-the-number-of-open-todos
  (doseq [s states]
    (is (= (count (remove :done? (vals (:todos s)))) (core/open-count s)))))
