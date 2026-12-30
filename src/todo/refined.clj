(ns todo.refined
  "`defdecision`: the TODO core's only way to define a decision function.

   It expands hive-domain's `defrefined` for one tree of todo.trees, at
   compile time, in Clojure AND in ClojureScript:

     - every side condition of the tree is re-checked on the bounded domain
       (a failing one refuses the compile, naming the obligation and the
       counterexample),
     - every side condition must carry the stamp `required-stamp` (default
       :proven) in the committed evidence bundle resources/evidence/<id>.edn,
       which must be current for the tree (its spec hash is the hash of the
       tree), else the compile is refused.

   The function body is the tree lowered by hive-domain.refine.lower. In
   ClojureScript the same `defn` form is emitted, without the JVM-side stamp
   record and with one call replaced (`browser-form`)."
  (:require [clojure.java.io :as io]
            [hive-domain.evidence :as evidence]
            [hive-domain.refine.lower :as lower]
            [todo.trees :as trees]
            [clojure.string :as str]
            [clojure.walk :as walk]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn required-stamp
  "The least stamp a side condition must carry: the system property
   todo.require-stamp (proven, model-checked, tested, unproven), default
   :proven."
  []
  (keyword (System/getProperty "todo.require-stamp" "proven")))

(defn bundle-of
  "The committed evidence bundle of decision `d`, or nil."
  [d]
  (some-> (io/resource (subs (:evidence-file d) (count "resources/")))
          io/file
          evidence/read))

(defn expansion
  "hive-domain.refine.lower/expansion of decision `id` as `sym`. Throws the
   typed refusal of defrefined (ex-data :reason :refine-lower/*)."
  ([sym id] (expansion sym id {}))
  ([sym id overrides]
   (let [d (trees/decision id)
         d (merge d overrides)]
     ;; a contract's :impl must name a defined function. In a ClojureScript
     ;; build the Clojure side of todo.core is not loaded yet, though the
     ;; compiler may have created an empty namespace of that name.
     (doseq [{:keys [impl]} (vals (get-in d [:options :contracts]))
             :when (and impl (not (resolve impl)))]
       (require (symbol (namespace impl))))
     (lower/expansion sym (:triple d)
                      (merge (:options d)
                             {:domain (:domain d) :values (:values d)
                              :bundle (if (contains? overrides :bundle)
                                        (:bundle overrides)
                                        (bundle-of d))
                              :require-stamp (or (:require-stamp overrides)
                                                 (required-stamp))})))))

(defn browser-form
  "The generated `definition` for ClojureScript: the call of hive-domain's
   `kleene-operands` becomes one of `todo.kleene`, which says why. Throws when
   another function of hive-domain is left in it: the ClojureScript compiler
   would only warn, and the page would fail when it runs."
  [definition]
  (let [form (walk/postwalk-replace
              {'hive-domain.expr.collection/kleene-operands 'todo.kleene/kleene-operands}
              definition)
        left (into (sorted-set)
                   (filter #(and (qualified-symbol? %)
                                 (str/starts-with? (namespace %) "hive-domain.")))
                   (tree-seq coll? seq form))]
    (when (seq left)
      (throw (ex-info (str "The generated code calls functions of hive-domain that have no ClojureScript replacement: "
                           (pr-str left))
                      {:calls left})))
    form))

(defmacro defdecision
  "Define `sym` as the generated function of decision `id` of todo.trees."
  [sym id]
  (let [{:keys [form]} (expansion sym id)
        [_ definition] form]
    (if (:ns &env)
      (browser-form definition)
      form)))

(defmacro spec-enum
  "The values of the enum type `type-id` of todo.trees, as a literal vector,
   so the wire and the page read the specification instead of restating it."
  [type-id]
  (let [[tag & values] (get-in trees/types [type-id :schema])]
    (assert (= :enum tag) (str type-id " is not an enum"))
    (vec values)))
