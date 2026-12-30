(ns todo.prove-machine
  "Prove the machine invariants of todo.model inductive in the Ansatz kernel
   and write the certificate index the checks re-verify.

     clojure -J-Xmx2g -M:kernel -m todo.prove-machine

   The obligations are hive-domain's (`hive-domain.lower.inductive` through
   `domain/compile-domain`): per invariant one initiation obligation and one
   consecution obligation per transition and declared input, every invariant
   a hypothesis of every step. The statement each certificate proves is the
   one hive-domain lowers; only the tactic script is chosen here, from the
   shape of the lowered proposition, smallest proof term first. A certificate
   counts only when `hive-domain.proof/attempt` admits it (the kernel
   re-checks the stored artifact against the statement).

   Writes resources/evidence/machine-certs/*.cbor (the artifacts),
   resources/evidence/machine-inductive.edn (obligation id -> certificate)
   and resources/evidence/machine-inductive-timings.edn."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [hive-domain.core :as domain]
            [hive-domain.lower.ansatz :as lower-ansatz]
            [hive-domain.proof :as proof]
            [todo.model :as model]
            [todo.prove :as prove]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def store "resources/evidence/machine-certs")
(def index-file "resources/evidence/machine-inductive.edn")
(def timings-file "resources/evidence/machine-inductive-timings.edn")

(defn obligations
  "Every inductive obligation of the todo machine, by obligation id."
  []
  (proof/machine-obligations (domain/compile-domain (model/spec-with-domain))))

(defn- chain
  "The hypotheses and the conclusion of a lowered proposition (=> h1 (=> h2 .. g))."
  [p]
  (loop [p p hs []]
    (if (and (seq? p) (= '=> (first p)))
      (recur (nth p 2) (conj hs (second p)))
      [hs p])))

(defn- state-symbols [p]
  (set (filter #(and (symbol? %) (re-find #"^state_" (name %)))
               (flatten (if (seq? p) p [p])))))

(defn- h [i] (symbol (str "h" i)))

(defn- intros [n] (mapv #(list 'intro (h %)) (range n)))

(defn- index-of [hs x] (first (keep-indexed (fn [i y] (when (= x y) i)) hs)))

(defn- omega-keeping
  "intro every hypothesis, clear those `keep?` rejects, then omega."
  [hs keep?]
  (-> (intros (count hs))
      (into (for [i (range (count hs)) :when (not (keep? i (nth hs i)))] (list 'clear (h i))))
      (conj '(omega))))

(defn candidates
  "Tactic scripts for lowered obligation `l`, in the order tried."
  [l]
  (let [[hs g] (chain (:prop l))
        n (count hs)
        goal-vars (state-symbols g)
        guard-vars (into goal-vars (state-symbols (last hs)))]
    (distinct
     (remove nil?
             [;; the conclusion is a hypothesis
              (when-let [i (index-of hs g)] (conj (intros n) (list 'exact (h i))))
              ;; the conclusion follows from a hypothesis implication and the last hypothesis
              (when (pos? n)
                (when-let [i (index-of (butlast hs) (list '=> (last hs) g))]
                  (conj (intros n) (list 'exact (list (h i) (h (dec n)))))))
              ;; apply the invariant hypothesis that concludes the goal, then omega on its premise over the hypotheses within the premise's fields
              (first (for [i (range n)
                           :let [hi (nth hs i)]
                           :when (and (seq? hi) (= '=> (first hi)) (= g (nth hi 2)))]
                       (let [premise-vars (state-symbols (second hi))]
                         (-> (intros n)
                             (conj (list 'apply (h i)))
                             (into (for [j (range n)
                                         :when (and (not= j i) (not (set/subset? (state-symbols (nth hs j)) premise-vars)))]
                                     (list 'clear (h j))))
                             (conj '(omega))))))
              ;; omega over the hypotheses that mention only the conclusion's and the last hypothesis' fields
              (omega-keeping hs (fn [_ x] (set/subset? (state-symbols x) guard-vars)))
              ;; omega over the hypotheses that share a field with the conclusion
              (omega-keeping hs (fn [_ x] (or (empty? (state-symbols x))
                                              (seq (set/intersection goal-vars (state-symbols x))))))
              ;; hive-domain's own script
              (:tactics l)]))))

(defn- artifact-size [certificate]
  (when-let [a (:artifact certificate)]
    (.length (io/file store (str (subs a (count "sha256:")) ".cbor")))))

(defn prove-one
  "Try each candidate script on obligation `o` until the kernel admits one.
   The certificate records the invariants the obligation assumes."
  [kernel o]
  (let [l (lower-ansatz/lower o)]
    (loop [[script & more] (candidates l) tries 1 spent 0]
      (let [started (System/nanoTime)
            r (proof/attempt (assoc kernel :prove (fn [x] ((:prove kernel) (assoc x :tactics script)))) o)
            ms (quot (- (System/nanoTime) started) 1000000)]
        (if (or (= :proven (:status r)) (empty? more))
          (cond-> (assoc r :ms (+ spent ms) :last-ms ms :tries tries :bytes (artifact-size (:certificate r)))
            (:certificate r) (assoc-in [:certificate :assumes] (:assumes o)))
          (recur more (inc tries) (+ spent ms)))))))

(defn -main
  "Prove every obligation without a certificate in the index; the index and
   the timings are written after each one, so a stopped run resumes."
  [& _]
  (let [kernel (prove/backend-over store)
        obs (obligations)
        index (atom (into (sorted-map) (select-keys (proof/read-index index-file) (keys obs))))
        timings (atom (into (sorted-map) (select-keys (proof/read-index timings-file) (keys obs))))]
    (doseq [[id o] obs :when (not (contains? @index id))]
      (let [r (prove-one kernel o)]
        (println (format "%-8s %7d ms %2d tries %10s B  %s" (name (:status r)) (:ms r) (:tries r)
                         (str (:bytes r)) (name id)))
        (flush)
        (when (and (= :proven (:status r)) (:verified? r))
          (swap! index assoc id (:certificate r))
          (proof/write-index! index-file @index))
        (swap! timings assoc id (select-keys r [:status :reason :error :ms :last-ms :tries :bytes]))
        (spit timings-file (pr-str @timings))))
    (println (pr-str {:obligations (count obs) :certified (count @index)
                      :statuses (frequencies (map :status (vals @timings)))
                      :total-ms (reduce + (map :ms (vals @timings)))}))
    (shutdown-agents)
    (System/exit (if (= (count obs) (count @index)) 0 1))))
