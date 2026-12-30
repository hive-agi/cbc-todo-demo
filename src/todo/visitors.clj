(ns todo.visitors
  "Which visitors have a list, and how much of it is kept. A registry is a map
  {visitor {:store store, :seen ms}}, where `ms` is the time of the visitor's
  last request. Every function here is pure; time is an argument.")

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def default-limits
  "The most the hosted app keeps: `:visitors` lists, `:todos` todos in each, a
  list no longer than `:idle-ms` after the visitor's last request."
  {:visitors 2000
   :todos 50
   :idle-ms (* 24 60 60 1000)})

(defn list-fits?
  "True when the core state holds no more todos than a visitor may keep."
  [{:keys [todos]} state]
  (<= (count (:todos state)) todos))

(defn- live? [{:keys [idle-ms]} now {:keys [seen]}]
  (<= (- now seen) idle-ms))

(defn list-of
  "The store of `visitor`, or nil when they have none or it is too old."
  [registry limits visitor now]
  (when-let [entry (get registry visitor)]
    (when (live? limits now entry)
      (:store entry))))

(defn seen
  "The registry after a request of `visitor`. An unknown visitor changes
  nothing."
  [registry visitor now]
  (cond-> registry
    (contains? registry visitor) (assoc-in [visitor :seen] now)))

(defn admit
  "The registry with a list for `visitor`. Lists that are too old go, then the
  ones seen longest ago, until the new one fits."
  [registry limits visitor store now]
  (let [room (dec (:visitors limits))
        others (filter #(live? limits now (val %)) (dissoc registry visitor))
        kept (if (> (count others) room)
               (take room (sort-by (comp - :seen val) others))
               others)]
    (assoc (into {} kept) visitor {:store store :seen now})))
