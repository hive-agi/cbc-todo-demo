(ns todo.kleene-test
  "The browser's helper answers what hive-domain's does, and the browser's form
   of a generated function calls nothing else of hive-domain."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-domain.expr.collection :as collection]
            [todo.kleene :as kleene]
            [todo.refined :as refined]
            [todo.trees :as trees]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- operand-lists
  "Every list of at most `n` values out of true, false and nil."
  [n]
  (mapcat #(nth (iterate (fn [found] (for [xs found x [true false nil]] (conj xs x))) [[]]) %)
          (range (inc n))))

(defn- run
  "What `f` answers for `op` over `values`, and how many operands it called."
  [f op values]
  (let [calls (atom 0)]
    [(f op (mapv (fn [v] (fn [] (swap! calls inc) v)) values)) @calls]))

(deftest the-browser-helper-is-hive-domains
  (is (= 121 (count (operand-lists 4))))
  (doseq [op [:and :or] values (operand-lists 4)]
    (is (= (run collection/kleene-operands op values) (run kleene/kleene-operands op values))
        (pr-str op values))))

(deftest the-browser-form-calls-no-other-function-of-hive-domain
  (doseq [id (keys trees/decisions)
          :let [[_ definition] (:form (refined/expansion (symbol (name id)) id))]]
    (is (some? (refined/browser-form definition)) (name id)))
  (testing "a call that has no replacement is refused, not left for the browser to find"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no ClojureScript replacement"
                          (refined/browser-form '(defn f [xs] (hive-domain.expr.collection/member? 1 xs)))))))
