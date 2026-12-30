(ns todo.conformance-test
  "Conformance: replay command traces through the REAL http server (http-kit,
  EDN over a socket) and, beside it, through the core in memory. After every
  command compare: the response's result with the core's result, the
  response's list with (visible model :all), GET /api/todos for each filter
  with (visible model f), and the server's stored state with the model state.
  Every mismatch is a difference; the test demands 0."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [org.httpkit.client :as client]
            [todo.core :as core]
            [todo.server :as server]
            [todo.wire :as wire]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; ---------------------------------------------------------------- traces

(def gen-id (gen/choose 0 6))
(def gen-title (gen/elements ["milk" "bread" "" "  " "call mom" "ünïcødé ✓" "a\"b" "x y z"
                             (apply str (repeat 300 "w"))]))

(def gen-command
  (gen/one-of
   [(gen/fmap (fn [t] {:op :add :title t}) gen-title)
    (gen/fmap (fn [i] {:op :toggle :id i}) gen-id)
    (gen/fmap (fn [[i t]] {:op :rename :id i :title t}) (gen/tuple gen-id gen-title))
    (gen/fmap (fn [i] {:op :delete :id i}) gen-id)]))

(def gen-trace (gen/vector gen-command 0 30))

(def fixed-traces
  "Hand-written traces naming the requirements' typical cases."
  [[{:op :add :title "milk"} {:op :toggle :id 1} {:op :toggle :id 1}]
   [{:op :add :title "a"} {:op :add :title "b"} {:op :delete :id 1} {:op :delete :id 1}]
   [{:op :add :title ""} {:op :add :title "   "} {:op :rename :id 1 :title "x"}]
   [{:op :add :title "a"} {:op :rename :id 1 :title " "} {:op :rename :id 1 :title "b"}]
   [{:op :toggle :id 42} {:op :delete :id 0}]])

;; ---------------------------------------------------------------- replay

(defn- http-edn [method url & [body]]
  (let [{:keys [status body error]} @(client/request {:method method :url url :body body :as :text
                                                      :headers {"Content-Type" "application/edn"}})]
    (when error (throw error))
    {:status status :body (edn/read-string body)}))

(defn replay
  "Run one trace against a fresh server and a fresh model. Returns the
  vector of differences (empty when the server conforms)."
  [trace]
  (let [srv (server/start! {:port 0})
        base (str "http://127.0.0.1:" (:port srv))]
    (try
      (loop [model (core/init) [cmd & more :as cmds] trace i 0 diffs []]
        (if (empty? cmds)
          diffs
          (let [{model' :state expected :result} (core/step model cmd)
                resp (http-edn :post (str base "/api/step") (wire/write-edn cmd))
                lists (into {} (for [f (sort wire/filters)]
                                 [f (:todos (:body (http-edn :get (str base "/api/todos?filter=" (name f)))))]))
                d (cond-> []
                    (not= 200 (:status resp))
                    (conj {:step i :cmd cmd :what :status :got (:status resp)})
                    (not= expected (get-in resp [:body :result]))
                    (conj {:step i :cmd cmd :what :result :want expected :got (get-in resp [:body :result])})
                    (not= (core/visible model' :all) (get-in resp [:body :todos]))
                    (conj {:step i :cmd cmd :what :step-list})
                    (not= model' @(:store srv))
                    (conj {:step i :cmd cmd :what :state :want model' :got @(:store srv)}))
                d (into d (for [f (sort wire/filters)
                                :when (not= (core/visible model' f) (lists f))]
                            {:step i :cmd cmd :what [:visible f] :want (core/visible model' f) :got (lists f)}))]
            (recur model' more (inc i) (into diffs d)))))
      (finally ((:stop srv))))))

;; ---------------------------------------------------------------- tests

(deftest fixed-traces-conform
  (doseq [t fixed-traces]
    (is (= [] (replay t)) (pr-str t))))

(def generated-runs 100)

(deftest generated-traces-conform
  (let [r (tc/quick-check generated-runs
                          (prop/for-all [t gen-trace] (empty? (replay t)))
                          :seed 1208)]
    (testing (pr-str (select-keys r [:seed :num-tests :shrunk]))
      (is (true? (:pass? r))))
    (println "conformance:" (:num-tests r) "generated traces + "
             (count fixed-traces) "fixed traces, differences: "
             (if (:pass? r) 0 (pr-str (get-in r [:shrunk :smallest]))))))
