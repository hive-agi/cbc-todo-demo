(ns todo.prove
  "Discharge every side condition of every decision tree through the Ansatz
   kernel (hive-ansatz) and write the evidence bundles defdecision reads.

     clojure -M:kernel -m todo.prove

   A side condition is :proven only when the kernel re-verifies the stored
   certificate (hive-domain.proof/attempt). Anything else is written as it is
   (:unproven), and defdecision then refuses to compile at :proven."
  (:require [clojure.java.io :as io]
            [hive-domain.core :as domain]
            [hive-domain.evidence :as evidence]
            [hive-domain.examples.refine :as rf]
            [hive-domain.proof :as proof]
            [hive-domain.tools :as tools]
            [todo.trees :as trees]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn backend-over
  "The kernel backend storing and reading artifacts under the directory
   `store`; nil when hive-ansatz is not on the classpath. Creates nothing:
   storing an artifact creates the directory, reading from a missing one
   answers :artifact-missing."
  [store]
  (some-> (tools/ansatz-ports (io/file store))
          proof/ansatz-backend))

(defn backend
  "The kernel backend, certificates stored under resources/evidence/certs; nil when
   hive-ansatz is not on the classpath."
  []
  (backend-over "resources/evidence/certs"))

(defn obligations
  "Every side condition of decision `d` that defrefined checks, as proof
   obligations: the rules' conditions and the contract effect conditions."
  [{:keys [domain vars triple contracts]}]
  (rf/all-obligations (cond-> {:types (:types (domain/normalize domain)) :vars vars}
                        contracts (assoc :contracts contracts))
                      triple))

(defn bundle
  "The evidence bundle of decision `d` from the kernel results `results`."
  [{:keys [id domain triple options]} results]
  (let [laws (into {} (map (fn [{:keys [id]}] [id {:kind :refinement :params {} :assert true}]))
                   (rf/all-conditions triple options))]
    (evidence/bundle {:domain (domain/normalize domain) :laws laws :machines {}
                      :proofs results}
                     {:module (str "todo-" (name id))})))

(defn prove-decision!
  "Prove decision `id`, write its bundle, return a summary row."
  [kernel id]
  (let [d (trees/decision id)
        started (System/nanoTime)
        results (into (sorted-map)
                      (map (fn [[oid o]] [oid (proof/attempt kernel o)]))
                      (obligations d))
        b (bundle d results)
        file (evidence/write! (io/file (:evidence-file d)) b)]
    {:decision id :file file :ms (quot (- (System/nanoTime) started) 1000000)
     :statuses (frequencies (map :status (vals results)))
     :open (vec (keep (fn [[oid r]] (when (not= :proven (:status r))
                                      [oid (select-keys r [:status :reason :error])]))
                      results))}))

(defn -main [& _]
  (if-let [kernel (backend)]
    (let [rows (mapv #(prove-decision! kernel %) (sort (keys trees/decisions)))]
      (doseq [{:keys [decision statuses ms open]} rows]
        (println (format "%-18s %-24s %6d ms %s" (name decision) (pr-str statuses) ms
                         (if (seq open) (pr-str open) ""))))
      (shutdown-agents)
      (System/exit (if (every? (comp empty? :open) rows) 0 1)))
    (do (println "hive-ansatz and the Ansatz kernel are not on the classpath: use -M:kernel")
        (System/exit 1))))
