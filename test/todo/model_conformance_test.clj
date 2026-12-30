(ns todo.model-conformance-test
  "Model conformance over HTTP: the real http-kit server, running the
   generated todo.core, against the todo-list MACHINE of todo.model.

   For EVERY reachable state of the bounded machine (3 ids; the states and
   the shortest path to each come from the checked certificate) and EVERY
   command a user can send there (add with an ok / blank / too-long title,
   toggle, rename with each title class, delete, each on ids 1..3, plus
   toggle and delete of an id that never existed), the test replays the path
   and the command through POST /api/step, then compares:

     - the model enables a transition for the command  <=>  the server
       answers {:ok true}; else it answers {:refused r} with r the reason the
       requirements name (unknown id first, then the title class),
     - the server's stored state (GET /api/state), abstracted to slots, equals
       the model's next state (or the unchanged state after a refusal).

   Stamp: tested, exhaustive on the bounded model (3 ids), not beyond it."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-domain.certificate :as cert]
            [hive-domain.transition :as transition]
            [todo.core :as core]
            [todo.model :as model]
            [todo.server :as server])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
            HttpResponse$BodyHandlers]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private client (HttpClient/newHttpClient))

(defn- http [method port path body]
  (let [b (cond-> (HttpRequest/newBuilder (URI. (str "http://127.0.0.1:" port path)))
            (= :post method) (.POST (HttpRequest$BodyPublishers/ofString (pr-str body)))
            (= :post method) (.header "Content-Type" "application/edn"))
        resp (.send client (.build b) (HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode resp) :body (edn/read-string (.body resp))}))

(def titles
  "A concrete title per title class of the model."
  {:ok "buy milk" :blank "   " :too-long (apply str (repeat (inc 200) "x"))})

(defn abstract
  "The core's state as the model's state: slot r is :free while r has not
   been allocated, :gone once deleted, else :open or :done; title-r is the
   class of its title (titles in the core are always valid, so :ok) or :none."
  [{:keys [todos next-id]}]
  (into {:next next-id}
        (mapcat (fn [r]
                  (let [t (get todos r)
                        slot (cond (>= r next-id) :free (nil? t) :gone
                                   (:done? t) :done :else :open)]
                    [[(keyword (str "slot-" r)) slot]
                     [(keyword (str "title-" r)) (if t :ok :none)]])))
        model/slots))

(defn- commands
  "Every command at a state, each with the model transition labels it may
   take and the input class."
  []
  (concat
   (for [c [:ok :blank :too-long]] {:cmd {:op :add :title (titles c)} :class c :labels ["add"]})
   (for [r model/slots] {:cmd {:op :toggle :id r} :labels ["complete" "reopen"] :id r})
   (for [r model/slots c [:ok :blank :too-long]]
     {:cmd {:op :rename :id r :title (titles c)} :class c :labels ["rename"] :id r})
   (for [r model/slots] {:cmd {:op :delete :id r} :labels ["delete"] :id r})
   [{:cmd {:op :toggle :id 99} :labels [] :id 99}
    {:cmd {:op :delete :id 99} :labels [] :id 99}]))

(defn- model-step
  "The model's answer to `command` at `state`: [next-state] when a
   transition of the command is enabled, else nil."
  [transitions state {:keys [labels class id]}]
  (let [input (if class {:title class} {})
        ids (for [l labels r (if (= "add" l) [(:next state)] [id])]
              (keyword "todo.machine" (str l "-" r)))
        enabled (keep (fn [tid]
                        (when-let [t (get transitions tid)]
                          (when (transition/enabled? t state input)
                            (transition/step t state input))))
                      ids)]
    (first enabled)))

(defn- expected-reason [state {:keys [class id cmd]}]
  (let [live? (and id (#{:open :done} (get state (keyword (str "slot-" id)))))]
    (cond (and id (not live?)) :unknown-id
          (= :add (:op cmd)) (if (> (:next state) 3) :beyond-model class)
          :else class)))

(defn- path-to
  "The commands of the certificate's parent chain from the initial state to
   state index i."
  [{:keys [states parents]} i]
  (loop [i i acc ()]
    (if (zero? i)
      acc
      (let [[p t input] (nth parents i)
            label (name t)
            r (parse-long (re-find #"\d+$" label))
            op (cond (str/starts-with? label "add") {:op :add :title (titles (:title input))}
                     (str/starts-with? label "rename") {:op :rename :id r :title (titles (:title input))}
                     (str/starts-with? label "delete") {:op :delete :id r}
                     :else {:op :toggle :id r})]
        (recur p (cons op acc))))))

(deftest every-reachable-state-and-command-over-http
  (let [view (model/view)
        certificate (cert/read-certificate model/certificate-file)
        _ (is (:ok? (cert/check view certificate)) "the certificate checks first")
        transitions (:transitions (get-in (hive-domain.core/compile-domain (model/spec-with-domain))
                                          [:machines model/machine-id]))
        {:keys [port store stop]} (server/start! {:port 0})
        differences (atom [])
        cases (atom 0)]
    (try
      (doseq [i (range (count (:states certificate)))
              :let [state (nth (:states certificate) i)
                    path (path-to certificate i)]
              command (commands)
              :let [expected (model-step transitions state command)
                    reason (expected-reason state command)]
              :when (not= :beyond-model reason)]
        (reset! store (core/init))
        (doseq [c path] (http :post port "/api/step" c))
        (let [before (abstract (:body (http :get port "/api/state" nil)))
              {:keys [status body]} (http :post port "/api/step" (:cmd command))
              after (abstract (:body (http :get port "/api/state" nil)))
              want-result (if expected {:ok true} {:refused reason})
              got-result (select-keys (:result body) [:ok :refused])
              diff (cond-> []
                     (not= state before) (conj [:replay-reached before])
                     (not= 200 status) (conj [:status status])
                     (not= want-result got-result) (conj [:result got-result :want want-result])
                     (not= (or expected state) after) (conj [:state after :want (or expected state)]))]
          (swap! cases inc)
          (when (seq diff)
            (swap! differences conj {:state i :command (:cmd command) :diff diff}))))
      (finally (stop)))
    (println (format "model conformance over HTTP: %d reachable states, %d cases, differences: %d"
                     (count (:states certificate)) @cases (count @differences)))
    (is (= [] (take 5 @differences)))
    (is (< 500 @cases))))
