(ns todo.checks
  "The checks command and the trace report.

     clojure -M:kernel:test -m todo.checks

   1. kernel: every side condition of every refinement tree is stated again
      from the tree, lowered again, and its stored certificate is re-checked
      by the Ansatz kernel (the certificate must state exactly today's
      theorem). Stamp of a passing condition: proven.
   2. compile: every decision expands through defrefined at :proven (the
      same expansion the core compiles with).
   3. spec: hive-domain's compile and check of the machine DomainSpec
      (schema, types, guards, updates, laws, dead ends).
   4. model check: the committed hive-domain.certificate of the machine is
      re-checked in one pass (membership, exact reachability, closure,
      invariants, no undeclared dead end, the liveness goal's ranks, a
      replayed witness per killed guard mutant). Stamp: model-checked, bounds
      stated.
   5. tests: refusal (negative compile), model conformance over HTTP, web
      conformance over HTTP, server examples.
   6. the trace report: per requirement, its law, what establishes it and
      the stamp, then every function of todo.core with the requirements it
      serves.

   Exit 0 only when every step passes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as t]
            [hive-domain.certificate :as cert]
            [hive-domain.core :as domain]
            [hive-domain.lower.ansatz :as lower-ansatz]
            [hive-domain.proof :as proof]
            [hive-domain.tools :as tools]
            [todo.model :as model]
            [todo.prove :as prove]
            [todo.prove-machine :as prove-machine]
            [todo.refined :as refined]
            [todo.trees :as trees]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; ------------------------------------------------------------ 1. kernel

(def statement-keys
  "What a certificate states: the theorem's name, its binders and its
   proposition."
  [:theorem :params :prop])

(defn- lowers?
  "True when hive-domain can state obligation `o` as a kernel theorem: it is
   declared :ready-to-lower and its lowering neither refuses nor throws."
  [o]
  (and (= :ready-to-lower (:status o))
       (= :lowered (:status (try (lower-ansatz/lower o) (catch Throwable _not-lowerable nil))))))

(defn certificate-verdict
  "What the re-check answers for obligation `o` and its stored certificate
   `c`: :proven only when `c` states exactly the theorem `o` lowers to today
   (name, binders, proposition), records exactly the invariants that theorem
   assumes, and `kernel` re-checks the stored artifact against it; otherwise
   the reason (:no-certificate, :not-lowered, :statement-changed, the
   kernel's named refusal, or :kernel-rejected)."
  [kernel o c]
  (cond
    (nil? c) :no-certificate
    (not (lowers? o)) :not-lowered
    (not (proof/states-obligation? o c)) :statement-changed
    :else (let [verdict ((:verify kernel) c)]
            (cond (true? verdict) :proven
                  (keyword? verdict) verdict
                  :else :kernel-rejected))))

(defn kernel-recheck
  "Decision id -> {condition id -> :proven | reason}, re-checking every
   stored certificate with the kernel against the obligation stated today."
  [kernel]
  (into (sorted-map)
        (for [id (sort (keys trees/decisions))
              :let [d (trees/decision id)
                    bundle (refined/bundle-of d)]]
          [id (into (sorted-map)
                    (for [[oid o] (prove/obligations d)]
                      [oid (certificate-verdict kernel o (get-in bundle [:certificates oid]))]))])))

(defn certificates
  "Every committed certificate: [decision condition certificate]."
  []
  (for [id (sort (keys trees/decisions))
        [oid c] (:certificates (refined/bundle-of (trees/decision id)))]
    [id oid c]))

(defn shared-artifacts
  "Artifact address -> the distinct statements citing it, for every address
   that more than one statement cites. Empty when each artifact proves one
   statement."
  []
  (->> (certificates)
       (reduce (fn [m [_ _ c]] (update m (:artifact c) (fnil conj #{}) (select-keys c statement-keys)))
               {})
       (filter (fn [[_ statements]] (< 1 (count statements))))
       (into (sorted-map))))

(defn- flip-a-byte! [^java.io.File from ^java.io.File to]
  (let [bs (java.nio.file.Files/readAllBytes (.toPath from))
        i (quot (alength bs) 2)]
    (aset-byte bs i (unchecked-byte (bit-xor 1 (aget bs i))))
    (java.nio.file.Files/write (.toPath to) bs (make-array java.nio.file.OpenOption 0))))

(defn- forge-artifact!
  "Write into `store` an artifact for certificate `c` that proves its
   statement from an axiom it declares itself: the axiom
   `<theorem>_forged_axiom` of the statement's type, and the theorem `c`
   names whose proof is that axiom constant. The address it is stored under."
  [store c]
  (let [r requiring-resolve
        stated (:type-ansatz ((r 'ansatz.core/elab-signature) ((r 'ansatz.core/env))
                              ((r 'ansatz.core/parse-params) (:params c)) (:prop c)))
        name-of (r 'ansatz.kernel.name/from-string)
        axiom (str (:theorem c) "_forged_axiom")
        decls [((r 'ansatz.kernel.env/mk-axiom) (name-of axiom) [] stated)
               ((r 'ansatz.kernel.env/mk-thm) (name-of (str (:theorem c))) [] stated
                ((r 'ansatz.kernel.expr/const') (name-of axiom) []))]
        tmp (java.io.File/createTempFile "forged-" ".tmp" store)]
    ((r 'hive-ansatz.ports/write-decls!) ((r 'hive-ansatz.adapters.ansatz/cbor-codec))
                                         (.getPath tmp) decls)
    (let [address ((r 'hive-ansatz.lift/content-address)
                   (java.nio.file.Files/readAllBytes (.toPath tmp)))]
      (.renameTo tmp (io/file store ((r 'hive-ansatz.lift/artifact-file) address)))
      address)))

(defn tamper-checks
  "What the kernel answers for certificates altered on purpose. Every answer
   must be a refusal (anything but true):
     :other-prop      the certificate's statement is replaced by another
                      condition's (with its params), artifact kept
     :other-artifact  the certificate cites another condition's artifact
     :flipped-byte    the artifact's bytes are changed (in a scratch store)
     :forged-axiom    the certificate cites an artifact that declares an
                      axiom of the statement's type and proves the theorem
                      from it (in a scratch store)"
  [kernel]
  (let [[[_ _ c] [_ _ other]] (let [cs (vec (certificates))]
                                [(first cs) (first (remove #(= (:artifact (nth % 2)) (:artifact (nth (first cs) 2))) cs))])
        scratch (doto (io/file "target/tamper-store") .mkdirs)
        file-of (fn [address] (str (subs address (count "sha256:")) ".cbor"))
        original (io/file "resources/evidence/certs" (file-of (:artifact c)))
        _ (flip-a-byte! original (io/file scratch (file-of (:artifact c))))
        scratch-kernel (prove/backend-over scratch)
        forged (forge-artifact! scratch c)]
    {:other-prop ((:verify kernel) (merge c (select-keys other [:params :prop])))
     :other-artifact ((:verify kernel) (assoc c :artifact (:artifact other)))
     :flipped-byte ((:verify scratch-kernel) c)
     :forged-axiom ((:verify scratch-kernel) (assoc c :artifact forged))}))

;; ----------------------------------------------------------- 2. compile

(defn compile-all []
  (into (sorted-map)
        (for [id (keys trees/decisions)]
          [id (try (refined/expansion (symbol (name id)) id) :compiles
                   (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))])))

;; ------------------------------------------------------- 3 + 4. machine

(defn machine-checks []
  (let [spec (model/spec-with-domain)
        checked (domain/check spec)
        certificate (cert/check-file (model/view) model/certificate-file)]
    {:spec {:valid? (:valid? checked) :errors (vec (take 3 (:errors checked)))
            :dead-ends (get-in checked [:undeclared-dead-ends model/machine-id])}
     :certificate certificate}))

;; ------------------------------------------- 4b. machine, inductive

(defn inductive-recheck
  "Obligation id -> :proven | reason, for every inductive obligation of the
   machine as hive-domain states it today: its stored certificate must state
   exactly the theorem lowering produces now, and `kernel` (over the machine
   certificate store) re-checks the stored artifact. A missing certificate is
   :no-certificate. `index` defaults to the committed certificate index,
   `obligations` to every obligation of the machine."
  ([kernel] (inductive-recheck kernel (proof/read-index prove-machine/index-file)))
  ([kernel index] (inductive-recheck kernel index (prove-machine/obligations)))
  ([kernel index obligations]
   (into (sorted-map)
         (for [[oid o] obligations]
           [oid (certificate-verdict kernel o (get index oid))]))))

(defn machine-tamper-checks
  "What step 4b answers for machine certificates altered on purpose, each run
   through `inductive-recheck` exactly as 4b runs (statement comparison, then
   the kernel's re-check of the stored artifact). Every answer must be a
   refusal (anything but :proven):
     :stale-prop        the certificate's statement is replaced by another
                        obligation's (params and prop), artifact kept
     :deleted-artifact  the certificate's artifact is not in the store (an
                        empty scratch store)
     :flipped-byte      the artifact's bytes are changed (in a scratch store)
   :untampered is the same certificate unchanged, re-checked from `store`:
   it must be :proven, or the cases above refuse for a reason of their own.
   Only :deleted-artifact and :flipped-byte reach the kernel, so a 4b that
   skipped (:verify ...) would answer :proven for them."
  [store]
  (let [index (proof/read-index prove-machine/index-file)
        [oid o] (first (filter (fn [[oid _]] (contains? index oid)) (prove-machine/obligations)))
        c (get index oid)
        other (first (remove #(= (select-keys % [:params :prop]) (select-keys c [:params :prop])) (vals index)))
        file-of (fn [address] (str (subs address (count "sha256:")) ".cbor"))
        flipped (doto (io/file "target/machine-tamper-store/flipped") .mkdirs)
        _ (flip-a-byte! (io/file store (file-of (:artifact c))) (io/file flipped (file-of (:artifact c))))
        one (fn [store certificate]
              (get (inductive-recheck (prove/backend-over store) {oid certificate} {oid o}) oid))]
    {:obligation oid
     :untampered (one store c)
     :stale-prop (one store (merge c (select-keys other [:params :prop])))
     :deleted-artifact (one "target/machine-tamper-store/deleted" c)
     :flipped-byte (one flipped c)}))

(defn machine-tamper-ok?
  "True when `machine-tamper-checks` answered as it must: the untampered
   certificate :proven, every tampered one refused."
  [{:keys [untampered stale-prop deleted-artifact flipped-byte]}]
  (and (= :proven untampered)
       (every? #(and (some? %) (not= :proven %)) [stale-prop deleted-artifact flipped-byte])))

(defn inductive-by-invariant
  "Invariant label -> {:proven n :of m :established? bool} from `results`
   (obligation id -> verdict) of `obligations`. An invariant is established
   only when all its obligations are proven and every invariant they assume is
   established too (`hive-domain.proof/inductive-report`)."
  ([results] (inductive-by-invariant results (prove-machine/obligations)))
  ([results obligations]
   (let [found (into {} (for [[oid o] obligations]
                          [oid (assoc (select-keys o [:law :machine :invariant :kind :transition :input :assumes])
                                      :status (get results oid))]))
         report (get (proof/inductive-report found) model/machine-id)]
     (into (sorted-map)
           (for [[label _] model/invariants
                 :let [invariant (keyword "todo.machine" label)
                       own (filter #(= invariant (:invariant %)) (vals found))]]
             [label {:proven (count (filter #(= :proven (:status %)) own))
                     :of (count own)
                     :established? (= :proven (get-in report [invariant :status]))}])))))

(defn- inductive-ok? [by-invariant labels]
  (boolean (and (seq labels)
                (every? #(true? (get-in by-invariant [% :established?])) labels))))

;; ------------------------------------------------------------- 5. tests

(def test-namespaces
  '[todo.refusal-test todo.core-test todo.model-conformance-test todo.conformance-test
    todo.server-test todo.visitors-test todo.hosting-test todo.checks-test todo.kleene-test])

(defn run-tests []
  (apply require test-namespaces)
  (apply t/run-tests test-namespaces))

;; ------------------------------------------------------ 6. trace report

(defn machine-bound
  "The bound the machine is stated over, read from todo.model: the number of
   id slots and the largest value of :next."
  []
  {:ids (count model/slots) :next-max model/max-id})

(defn- decisions-of [requirement]
  (sort (keep (fn [[id {:keys [requirements]}]] (when (some #{requirement} requirements) id))
              trees/decisions)))

(defn- invariants-of [requirement]
  (sort (keep (fn [[label rs]] (when (some #{requirement} rs) label))
              model/invariant-requirements)))

(def ^:private tested-by
  "Requirement -> the tests that exercise it beyond the proofs. The core
   oracle is todo.core-test (an oracle over the map, written without the
   core); model conformance is todo.model-conformance-test (the machine's
   abstract state against the server over HTTP, 3 ids)."
  {:R1 "model conformance (title class :blank over HTTP)"
   :R2 "model conformance (title class :too-long over HTTP)"
   :R3 "model conformance (rename on every state)"
   :R4 "core oracle (unknown ids on every sampled state: refused, state identical) + model conformance (ids 1..3 in every state, id 99)"
   :R5 "model conformance (toggle on every state)"
   :R6 "core oracle (toggled-twice on both statuses; two toggle commands give back every sampled state)"
   :R7 "core oracle (visible equals a filter over :done? written without the core, every sampled state, 3 filters)"
   :R8 "model conformance (state abstraction compares :next)"
   :R9 "core oracle (delete leaves exactly the other todos, every sampled state) + model conformance (whole abstract state after every delete, 3 ids)"
   :R10 "core oracle (open-count equals the number of todos with :done? false, every sampled state)"
   :R11 "none beyond the certificate"})

(def ^:private proven-scope
  "Requirement -> what the proof covers, when it covers less than the law."
  {:R4 "the verdict only (a missing id answers :unknown-id); that nothing changes is shell code, tested"
   :R6 "on statuses, under the contract of toggled; the generated toggled-twice is not called by the shell"
   :R7 "per todo (which status a filter shows); the loop over the map is shell code, tested"})

(defn- stamp-line [kernel-ok? cert-ok? by-invariant requirement]
  (let [ds (decisions-of requirement)
        is (invariants-of requirement)
        {:keys [ids next-max]} (machine-bound)]
    (cond-> []
      (seq ds) (conj (str (if kernel-ok? "PROVEN by the kernel" "NOT PROVEN")
                          ": the side conditions of " (str/join ", " (map name ds))
                          " (for every value of their variables: unbounded lengths, every enum value)"
                          (when-let [scope (proven-scope requirement)] (str "; covers " scope))))
      (seq is) (conj (str (if (inductive-ok? by-invariant is) "PROVEN by the kernel (inductive)" "NOT PROVEN inductive")
                          ": invariants " (str/join ", " is) ", initiation and consecution, "
                          (reduce + (map #(:proven (get by-invariant %)) is)) "/"
                          (reduce + (map #(:of (get by-invariant %)) is)) " obligations"
                          "; ranges over every value of the state type (" ids " id slots, :next in 1.." next-max
                          "), so every reachable state of the " ids "-slot machine after any number of steps; not any number of ids"
                          "; trusts hive-domain's lowering of the spec to the kernel's statements"))
      (seq is) (conj (str (if cert-ok? "MODEL-CHECKED" "NOT MODEL-CHECKED")
                          ": invariants " (str/join ", " is)
                          " on all reachable states, bound " ids " ids"))
      (= :R9 requirement) (conj "BY CONSTRUCTION of the model only: transition delete-r updates slot r and title r and nothing else (no checked invariant states it)")
      (= :R11 requirement) (conj (str (if cert-ok? "MODEL-CHECKED" "NOT MODEL-CHECKED")
                                      ": liveness goal can-finish, every reachable state ranked, bound " ids " ids"))
      true (conj (str "TESTED: " (tested-by requirement))))))

(def core-functions
  "Every function of todo.core: generated from a tree, or handwritten shell."
  [["title-class" :generated :title-class] ["rename-verdict" :generated :rename-verdict]
   ["existing-verdict" :generated :existing-verdict] ["toggled" :generated :toggled]
   ["toggled-twice" :generated :toggled-twice] ["shown" :generated :shown]
   ["init" :shell [:R8]] ["title-length" :shell [:R1 :R2]] ["found" :shell [:R4]]
   ["status" :shell [:R5 :R7]] ["add" :shell [:R1 :R2 :R8]] ["toggle" :shell [:R4 :R5]]
   ["rename" :shell [:R3 :R4]] ["delete" :shell [:R4 :R9]] ["step" :shell [:R4]]
   ["visible" :shell [:R7]] ["open-count" :shell [:R10]]])

(defn trace-report [kernel-results compile-results machine by-invariant]
  (let [kernel-ok? (fn [r] (every? (fn [d] (every? #{:proven} (vals (get kernel-results d))))
                                   (decisions-of r)))
        compiled? (every? #{:compiles} (vals compile-results))
        cert-ok? (:ok? (:certificate machine))]
    (println "\n== TRACE REPORT: requirement -> law -> evidence -> stamp")
    (doseq [{:keys [id name text]} (:requirements trees/requirements)]
      (println (format "\n%s %s\n   law: %s" (clojure.core/name id) name text))
      (doseq [d (decisions-of id)]
        (println (format "   tree %s: {P} S {Q}, %d side conditions" (clojure.core/name d)
                         (count (get kernel-results d)))))
      (doseq [line (stamp-line (and compiled? (kernel-ok? id)) cert-ok? by-invariant id)]
        (println "   " line)))
    (println "\n== CODE -> REQUIREMENT (todo.core)")
    (doseq [[f kind x] core-functions]
      (println (format "   %-17s %-10s %s" f (clojure.core/name kind)
                       (if (= :generated kind)
                         (str "from tree " (clojure.core/name x) " -> "
                              (str/join " " (map clojure.core/name (:requirements (get trees/decisions x)))))
                         (str "handwritten, tested -> " (str/join " " (map clojure.core/name x)))))))
    (println "\n== NOT PROVEN")
    (doseq [line ["the shell of todo.core (map updates, trimming, counting, sorting, open-count): handwritten, tested only; `count` counts UTF-16 units, and trimming differs between Clojure and ClojureScript"
                  "the compile of todo.core reads the committed stamps; it does not run the kernel. Only `todo.checks` (with the :kernel alias) re-checks the artifacts"
                  "the standard axioms: the re-check refuses an artifact that declares anything but its theorem and the constants generated for it, and a theorem whose axiom closure leaves propext, Quot.sound and Classical.choice (tamper case :forged-axiom); those three are assumed, as in Lean"
                  "the lowering of the specification to the kernel's statements (hive-domain's Expr-to-kernel lowering: enum-to-Int encodings, the successor rewrite of each transition, the type bounds as hypotheses): trusted, not checked by the kernel. Every kernel stamp, the side conditions and the inductive invariants, proves the statement that lowering produces"
                  "the wire's command set (todo.wire/ops) is written by hand; its filter set is read from the specification"
                  (str "the machine invariants: proven inductive for the " (:ids (machine-bound)) "-slot machine (every reachable state, any run length); nothing is proven for more ids")
                  (str "the liveness goal can-finish (R11): model-checked for " (:ids (machine-bound)) " ids; not proven here")
                  "the HTTP layer, the wire decoding, the HTML page and the hosting (one list per visitor, limits): tested only"
                  "the browser: the same generated functions run there, with one helper of hive-domain replaced by todo.kleene (tested to answer the same); no test drives a browser"
                  "persistence: none (in-memory state)"
                  "R9 (delete removes exactly one) and R10 (open count): no invariant states them; they are tested"]]
      (println "   -" line))))

;; --------------------------------------------------------------- main

(defn -main [& _]
  (let [kernel (prove/backend)
        _ (when-not kernel
            (println "hive-ansatz and the Ansatz kernel are not on the classpath: use -M:kernel:test")
            (System/exit 2))
        kernel-results (kernel-recheck kernel)
        shared (shared-artifacts)
        tampered (tamper-checks kernel)
        compile-results (compile-all)
        machine (machine-checks)
        inductive (inductive-recheck (prove/backend-over prove-machine/store))
        by-invariant (inductive-by-invariant inductive)
        machine-tampered (machine-tamper-checks prove-machine/store)
        _ (do (println "== 1. kernel re-check of the side-condition certificates")
              (doseq [[d rs] kernel-results]
                (println (format "   %-18s %s" (name d) (pr-str (frequencies (vals rs))))))
              (println (format "   %d certificates, %d distinct artifacts, artifacts cited by more than one statement: %d"
                               (count (certificates)) (count (set (map (comp :artifact last) (certificates))))
                               (count shared)))
              (println "   tampered certificates, the kernel's answer (each must refuse):" (pr-str tampered))
              (println "== 2. defrefined at :proven")
              (doseq [[d r] compile-results] (println (format "   %-18s %s" (name d) r)))
              (println "== 3. machine spec check:" (pr-str (:spec machine)))
              (println "== 4. machine certificate:"
                       (pr-str (select-keys (:certificate machine) [:ok? :states :killed :attested :reason :failure])))
              (println "== 4b. machine invariants, inductive: kernel re-check of" (count inductive) "obligation certificates"
                       (pr-str (frequencies (vals inductive))))
              (doseq [[label r] by-invariant] (println (format "   %-24s %d/%d" label (:proven r) (:of r))))
              (println "   tampered machine certificates, 4b's answer (untampered must be :proven, each other must refuse):"
                       (pr-str (dissoc machine-tampered :obligation)))
              (println "== 5. tests"))
        tests (run-tests)
        ok? (and (every? (fn [rs] (every? #{:proven} (vals rs))) (vals kernel-results))
                 (empty? shared)
                 (not-any? true? (vals tampered))
                 (every? #{:compiles} (vals compile-results))
                 (:valid? (:spec machine))
                 (empty? (get-in machine [:spec :dead-ends :states]))
                 (:ok? (:certificate machine))
                 (seq inductive)
                 (every? #{:proven} (vals inductive))
                 (machine-tamper-ok? machine-tampered)
                 (zero? (+ (:fail tests) (:error tests))))]
    (trace-report kernel-results compile-results machine by-invariant)
    (println (if ok? "\nCHECKS: GREEN" "\nCHECKS: RED"))
    (shutdown-agents)
    (System/exit (if ok? 0 1))))
