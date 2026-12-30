(ns todo.trees
  "The refinement trees of every decision the TODO core makes, as data.

   Each tree is a Hoare triple {P} S {Q} in the refinement language of
   hive-domain (hive-domain.examples.refine): P and Q are the specification,
   S is the program. `defdecision` (todo.refined) lowers S to the function the
   core calls, after every side condition of the tree is discharged. Q reads
   the requirement parameters (requirements.edn); S is written by hand, so a
   changed requirement is checked against the old program.

   Every tree carries the requirement ids its postcondition states."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-domain.evidence :as evidence]
            [hive-domain.refine.lower :as lower]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def requirements
  "requirements.edn, read once."
  (edn/read-string (slurp (io/resource "todo/requirements.edn"))))

(def max-title
  "R2's bound, read from the requirements."
  (:max-title requirements))

(defn- v [x] [:var x])
(def ^:private ret [:var :refine/ret])

(def types
  "Every type a decision variable ranges over. The integer is unbounded above:
   the kernel proves the side conditions for every natural number."
  {:todo/len {:schema [:int {:min 0}]}
   :todo/class {:schema [:enum :ok :blank :too-long]}
   :todo/found {:schema [:enum :found :missing]}
   :todo/verdict {:schema [:enum :ok :blank :too-long :unknown-id]}
   :todo/status {:schema [:enum :open :done]}
   :todo/filter {:schema [:enum :all :open :done]}
   :todo/seen {:schema [:enum :shown :hidden]}})

(def ^:private enum-values
  {:todo/class [:ok :blank :too-long]
   :todo/found [:found :missing]
   :todo/verdict [:ok :blank :too-long :unknown-id]
   :todo/status [:open :done]
   :todo/filter [:all :open :done]
   :todo/seen [:shown :hidden]})

(def len-values
  "The bounded domain the expansion re-checks every side condition on (the
   kernel proof covers every length; this check is what names a
   counterexample at compile time)."
  (range 0 (+ max-title 60)))

(def toggled-contract
  "What a call of `toggled` may assume: it is the postcondition of the
   `toggled` tree, with the input named :k."
  {:params [:k] :pre true
   :post [:and [:implies [:= (v :k) :open] [:= ret :done]]
          [:implies [:= (v :k) :done] [:= ret :open]]]
   :frame #{}
   :result [:if [:= (v :k) :open] :done :open]
   :impl 'todo.core/toggled})

(def rules-proof
  "The refinement rules the trees rest on are proven: hive-ansatz 0.1.6's
   rules certificate, for the rule table of this hive-domain. defrefined
   accepts a :proven tree only when this names the live rule table and the
   certificate's bytes on the classpath hash to its sha256."
  {:rule-table-hash "sha256:791f1830b5430299cd6306a03593c5f3c7792e0baf1257789b556da120b89be7"
   :certificate lower/rules-certificate})

(def decisions
  "Decision id -> {:triple :vars :requirements :contracts?}."
  {:title-class
   {:requirements [:R1 :R2]
    :vars {:len :todo/len :class :todo/class}
    :triple
    {:pre [:>= (v :len) 0]
     :post [:and
            [:implies [:< (v :len) 1] [:= ret :blank]]
            [:implies [:> (v :len) max-title] [:= ret :too-long]]
            [:implies [:and [:>= (v :len) 1] [:<= (v :len) max-title]] [:= ret :ok]]]
     :frame #{:class} :result (v :class)
     :stmt [:case
            [[:< (v :len) 1] [:assign {:class :blank}]]
            [[:> (v :len) 200] [:assign {:class :too-long}]]
            [[:and [:>= (v :len) 1] [:<= (v :len) 200]] [:assign {:class :ok}]]]}}

   :rename-verdict
   {:requirements [:R1 :R2 :R3 :R4]
    :vars {:len :todo/len :found :todo/found :verdict :todo/verdict}
    :triple
    {:pre [:>= (v :len) 0]
     :post [:and
            [:implies [:= (v :found) :missing] [:= ret :unknown-id]]
            [:implies [:and [:= (v :found) :found] [:< (v :len) 1]] [:= ret :blank]]
            [:implies [:and [:= (v :found) :found] [:> (v :len) max-title]] [:= ret :too-long]]
            [:implies [:and [:= (v :found) :found] [:>= (v :len) 1] [:<= (v :len) max-title]]
             [:= ret :ok]]]
     :frame #{:verdict} :result (v :verdict)
     :stmt [:case
            [[:= (v :found) :missing] [:assign {:verdict :unknown-id}]]
            [[:and [:= (v :found) :found] [:< (v :len) 1]] [:assign {:verdict :blank}]]
            [[:and [:= (v :found) :found] [:> (v :len) 200]] [:assign {:verdict :too-long}]]
            [[:and [:= (v :found) :found] [:>= (v :len) 1] [:<= (v :len) 200]]
             [:assign {:verdict :ok}]]]}}

   :existing-verdict
   {:requirements [:R4]
    :vars {:found :todo/found :verdict :todo/verdict}
    :triple
    {:pre true
     :post [:and [:implies [:= (v :found) :missing] [:= ret :unknown-id]]
            [:implies [:= (v :found) :found] [:= ret :ok]]]
     :frame #{:verdict} :result (v :verdict)
     :stmt [:case
            [[:= (v :found) :missing] [:assign {:verdict :unknown-id}]]
            [[:= (v :found) :found] [:assign {:verdict :ok}]]]}}

   :toggled
   {:requirements [:R5]
    :vars {:k :todo/status :next :todo/status}
    :triple
    {:pre true
     :post (:post toggled-contract)
     :frame #{:next} :result (v :next)
     :stmt [:case
            [[:= (v :k) :open] [:assign {:next :done}]]
            [[:= (v :k) :done] [:assign {:next :open}]]]}}

   :toggled-twice
   {:requirements [:R6]
    :vars {:status :todo/status :once :todo/status :twice :todo/status
           :k :todo/status}
    :contracts {:todo/toggled toggled-contract}
    :triple
    {:pre true
     :post [:= ret (v :status)]
     :frame #{:once :twice} :result (v :twice)
     :stmt [:seq
            [:call :todo/toggled {:k (v :status)} :into :once]
            [:and [:implies [:= (v :status) :open] [:= (v :once) :done]]
             [:implies [:= (v :status) :done] [:= (v :once) :open]]]
            [:call :todo/toggled {:k (v :once)} :into :twice]]}}

   :shown
   {:requirements [:R7]
    :vars {:filter :todo/filter :status :todo/status :seen :todo/seen}
    :triple
    {:pre true
     :post [:and
            [:implies [:= (v :filter) :all] [:= ret :shown]]
            [:implies [:and [:= (v :filter) :open] [:= (v :status) :open]] [:= ret :shown]]
            [:implies [:and [:= (v :filter) :open] [:= (v :status) :done]] [:= ret :hidden]]
            [:implies [:and [:= (v :filter) :done] [:= (v :status) :done]] [:= ret :shown]]
            [:implies [:and [:= (v :filter) :done] [:= (v :status) :open]] [:= ret :hidden]]]
     :frame #{:seen} :result (v :seen)
     :stmt [:case
            [[:= (v :filter) :all] [:assign {:seen :shown}]]
            [[:= (v :filter) :open]
             [:case [[:= (v :status) :open] [:assign {:seen :shown}]]
              [[:= (v :status) :done] [:assign {:seen :hidden}]]]]
            [[:= (v :filter) :done]
             [:case [[:= (v :status) :done] [:assign {:seen :shown}]]
              [[:= (v :status) :open] [:assign {:seen :hidden}]]]]]}}})

(defn decision
  "The decision `id`, with what defrefined and the prover need: the DomainSpec
   whose hash binds its evidence (its version is the hash of the decision
   itself, so ANY change to the tree, its vars or its contracts makes the
   committed bundle stale), the bounded `:values` and the evidence file."
  [id]
  (let [{:keys [triple vars contracts] :as d} (get decisions id)
        own (evidence/sha256 (evidence/canonical-form (dissoc d :requirements)))]
    (when-not d (throw (ex-info (str "No decision " id) {:decision id})))
    (assoc d
           :id id
           :domain {:domain/id (keyword "todo.decision" (name id))
                    :domain/version own
                    :types (select-keys types (set (vals vars)))
                    :laws {} :machines {} :operations {}}
           :values (fn [x]
                     (let [t (get vars x)]
                       (if (= :todo/len t) len-values (get enum-values t))))
           :evidence-file (str "resources/evidence/" (name id) ".edn")
           :options (cond-> {:rules-proof rules-proof} contracts (assoc :contracts contracts)))))
