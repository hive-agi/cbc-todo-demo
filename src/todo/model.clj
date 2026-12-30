(ns todo.model
  "The todo-list machine as a hive-domain DomainSpec: state, commands as
   transitions with guards and updates, invariants and a liveness goal.

   Reused from hive-domain's examples/todo.cljc: the slot encoding
   (one enum slot per id, :free :open :done :gone, a :next id counter, ids
   never reused) and the allocation invariants. Changed: no live limit (the
   demo has none), toggle is two transitions (complete open->done, reopen
   done->open), rename is modelled, and each slot carries the CLASS of its
   title (:none :ok :blank :too-long; the class is what the generated
   title-class decides), so a blank or too long title is a step the guards
   must refuse and the invariants can see.

   hive-domain states no law over a map of any size to the kernel, so the model
   is BOUNDED: three ids. The real core keeps any number of todos in a map;
   the conformance test replays this machine's traces against it over HTTP."
  (:require [hive-domain.certificate :as cert]
            [hive-domain.expr]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def slots [1 2 3])
(def max-id (inc (count slots)))

(defn- f [k] [:get [:var :state] k])
(defn- slot-key [r] (keyword (str "slot-" r)))
(defn- title-key [r] (keyword (str "title-" r)))
(defn- slot [r] (f (slot-key r)))
(defn- title [r] (f (title-key r)))
(def ^:private input-title [:get [:var :input] :title])
(def ^:private title-ok [:= input-title :ok])
(defn- id [label] (keyword "todo.machine" label))

(def title-inputs
  "The title classes a title-taking command may carry."
  [{:title :ok} {:title :blank} {:title :too-long}])

(defn- transition [label r guard updates & [inputs]]
  [(id (str label "-" r))
   {:id (id (str label "-" r)) :state (id "state")
    :input (if inputs (id "title-input") (id "no-input"))
    :input-domain (or inputs [{}])
    :guard guard :updates updates}])

(def live #{:open :done})

(defn transitions
  "Every transition, five per slot."
  []
  (into (sorted-map)
        (mapcat (fn [r]
                  (let [k (slot-key r) t (title-key r)]
                    [(transition "add" r [:and [:= (f :next) r] title-ok]
                                 {k :open t input-title :next [:+ (f :next) 1]} title-inputs)
                     (transition "complete" r [:= (slot r) :open] {k :done})
                     (transition "reopen" r [:= (slot r) :done] {k :open})
                     (transition "rename" r [:and [:in (slot r) live] title-ok]
                                 {t input-title} title-inputs)
                     (transition "delete" r [:in (slot r) live] {k :gone t :none})])))
        slots))

(def invariant-requirements
  "invariant label -> the requirement ids it states."
  (into (sorted-map)
        (concat
         (for [r slots] [(str "free-is-unallocated-" r) [:R8]])
         (for [r slots] [(str "unallocated-is-free-" r) [:R8]])
         [["next-in-range" [:R8]]]
         (for [r slots] [(str "live-title-valid-" r) [:R1 :R2]])
         (for [r slots] [(str "dead-has-no-title-" r) []]))))

(def invariants
  "label -> assertion. The allocation invariants say an id is used iff it is
   below :next: a new todo takes a fresh id and an id is never reused (R8).
   A live todo has a valid title (R1, R2); a free or deleted slot has none."
  (into (sorted-map)
        (concat
         (for [r slots] [(str "free-is-unallocated-" r) [:implies [:= (slot r) :free] [:<= (f :next) r]]])
         (for [r slots] [(str "unallocated-is-free-" r) [:implies [:<= (f :next) r] [:= (slot r) :free]]])
         [["next-in-range" [:<= (f :next) max-id]]]
         (for [r slots] [(str "live-title-valid-" r) [:implies [:in (slot r) live] [:= (title r) :ok]]])
         (for [r slots] [(str "dead-has-no-title-" r)
                         [:implies [:in (slot r) #{:free :gone}] [:= (title r) :none]]]))))

(def goal
  "R11: a state with no open todo. A reachability goal: the certificate
   ranks every reachable state by its distance to one."
  (into [:and] (for [r slots] [:not= (slot r) :open])))

(def initial
  (into {:next 1} (mapcat (fn [r] [[(slot-key r) :free] [(title-key r) :none]])) slots))

(defn spec
  "The DomainSpec of the todo machine."
  []
  {:domain/id (id "v1") :domain/version "0.2.0"
   :types {(id "slot") {:schema [:enum :free :open :done :gone]}
           (id "title-class") {:schema [:enum :none :ok :blank :too-long]}
           (id "state") {:schema (into [:map {:closed true}]
                                       (concat (mapcat (fn [r] [[(slot-key r) (id "slot")]
                                                                [(title-key r) (id "title-class")]])
                                                       slots)
                                               [[:next [:int {:min 1 :max max-id}]]]))}
           (id "no-input") {:schema [:map {:closed true}]}
           (id "title-input") {:schema [:map {:closed true} [:title (id "title-class")]]}}
   :operations {}
   :laws (into {(id "can-finish") {:kind :liveness :params {:state (id "state")}
                                   :assert goal :targets #{:recife}}}
               (for [[label a] invariants]
                 [(id label) {:kind :invariant :params {:state (id "state")}
                              :assert a :targets #{:ansatz}}]))
   :machines {(id "list") {:state (id "state")
                           :initial initial
                           :terminal (into [:and] (for [r slots] [:= (slot r) :gone]))
                           :commands {}
                           :invariants (mapv id (keys invariants))
                           :liveness [(id "can-finish")]
                           :transitions (transitions)}}})

(def machine-id (id "list"))

(defn- product
  "Every value of the state type: 4^3 slots x 4^3 title classes x 4 next
   ids = 16384, above the enumeration limit hive-domain derives on its own."
  []
  (reduce (fn [acc [k vs]] (for [s acc v vs] (assoc s k v)))
          [{}]
          (concat (mapcat (fn [r] [[(slot-key r) [:free :open :done :gone]]
                                   [(title-key r) [:none :ok :blank :too-long]]])
                          slots)
                  [[:next (range 1 (inc max-id))]])))

(defn spec-with-domain
  "`spec` with its machine's finite state domain declared: the states of the
   type where every invariant holds (computed here by evaluating the
   invariants over the whole type). A step that breaks an invariant then
   leaves the domain, which the certificate's :closure property refuses."
  []
  (let [s (spec)
        asserts (vals invariants)]
    (assoc-in s [:machines machine-id :state-domain]
              (filterv (fn [st] (every? #(true? (hive-domain.expr/evaluate % {:state st})) asserts))
                       (product)))))

(def certificate-file "resources/evidence/machine.certificate.edn")

(defn view [] (cert/machine-view (spec-with-domain) machine-id))
