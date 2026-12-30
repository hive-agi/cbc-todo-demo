(ns todo.core
  "The TODO core, ONE file run by the server (Clojure) and the page
   (ClojureScript).

   Every decision is a generated function: `defdecision` lowers a refinement
   tree of todo.trees after its side conditions are discharged (kernel
   certificates in resources/evidence). The rest of this file is the shell
   that applies what a decision permits to the collection of todos; it is
   listed as handwritten and only tested (README, trace report).

   Interface:
     (init)                -> state {:todos {id {:id :title :done?}} :next-id n}
     (step state command)  -> {:state s :result r}
        command {:op :add :title s} | {:op :toggle :id n}
              | {:op :rename :id n :title s} | {:op :delete :id n}
        result  {:ok true :id n}, or {:refused reason} with the state
                unchanged; reason one of :blank :too-long :unknown-id
     (visible state filter) -> vector of todos sorted by id, filter
                               :all :open :done"
  (:require [clojure.string :as str]
            ;; the generated functions call it in the browser
            #?(:cljs [todo.kleene])
            #?(:clj [todo.refined :refer [defdecision]]))
  #?(:cljs (:require-macros [todo.refined :refer [defdecision]])))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; ------------------------------------------------- generated decisions

(defdecision title-class :title-class)          ; R1 R2
(defdecision rename-verdict :rename-verdict)    ; R1 R2 R3 R4
(defdecision existing-verdict :existing-verdict) ; R4
(defdecision toggled :toggled)                  ; R5
(defdecision toggled-twice :toggled-twice)      ; R6 (checked, not called)
(defdecision shown :shown)                      ; R7

;; ------------------------------------------------------------- shell

(defn init [] {:todos {} :next-id 1})

(defn- title-length
  "The trimmed length of a title, the variable :len of the title trees."
  [title]
  (count (str/trim (str title))))

(defn- found [state id] (if (contains? (:todos state) id) :found :missing))
(defn- status [todo] (if (:done? todo) :done :open))
(defn- refused [state verdict] {:state state :result {:refused verdict}})

(defn- add [state {:keys [title]}]
  (let [verdict (title-class (title-length title))]
    (if (= :ok verdict)
      (let [id (:next-id state)]
        {:state (-> state
                    (assoc-in [:todos id] {:id id :title (str/trim title) :done? false})
                    (assoc :next-id (inc id)))
         :result {:ok true :id id}})
      (refused state verdict))))

(defn- toggle [state {:keys [id]}]
  (let [verdict (existing-verdict (found state id))]
    (if (= :ok verdict)
      {:state (assoc-in state [:todos id :done?]
                        (= :done (toggled (status (get-in state [:todos id])))))
       :result {:ok true :id id}}
      (refused state verdict))))

(defn- rename [state {:keys [id title]}]
  (let [verdict (rename-verdict (found state id) (title-length title))]
    (if (= :ok verdict)
      {:state (assoc-in state [:todos id :title] (str/trim title))
       :result {:ok true :id id}}
      (refused state verdict))))

(defn- delete [state {:keys [id]}]
  (let [verdict (existing-verdict (found state id))]
    (if (= :ok verdict)
      {:state (update state :todos dissoc id) :result {:ok true :id id}}
      (refused state verdict))))

(def ^:private steps {:add add :toggle toggle :rename rename :delete delete})

(defn step
  "Apply `command` to `state`. A command whose :op is not one of the four is
   a wire error and never reaches here (todo.wire validates the shape)."
  [state command]
  ((get steps (:op command)) state command))

(defn visible
  "The todos `filter` shows, by id: each todo is kept when the generated
   `shown` says :shown."
  [state which]
  (into [] (comp (map val) (filter #(= :shown (shown which (status %)))))
        (sort-by key (:todos state))))

(defn open-count [state] (count (visible state :open)))
