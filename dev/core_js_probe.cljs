(ns core-js-probe
  "Probe: run the ClojureScript build of todo.core on a fixed command list
   and print every result and the final visible lists, as EDN, so the JVM
   run of the same list can be compared."
  (:require [todo.core :as core]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def commands
  [{:op :add :title "milk"} {:op :add :title "   "} {:op :add :title (apply str (repeat 201 "x"))}
   {:op :add :title " bread "} {:op :toggle :id 1} {:op :toggle :id 9} {:op :rename :id 2 :title ""}
   {:op :rename :id 2 :title "rye"} {:op :delete :id 1} {:op :delete :id 1} {:op :toggle :id 2}
   {:op :toggle :id 2} {:op :add :title "eggs"} {:op :toggle :id 3}])

(defn run []
  (let [[state results] (reduce (fn [[s rs] c] (let [{:keys [state result]} (core/step s c)] [state (conj rs result)]))
                                [(core/init) []] commands)]
    {:results results :all (core/visible state :all) :open (core/visible state :open)
     :done (core/visible state :done)}))

(defn -main [] (prn (run)))
(set! *main-cli-fn* -main)
