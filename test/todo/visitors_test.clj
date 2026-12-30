(ns todo.visitors-test
  "The registry of lists keeps its limits, whatever the order of requests."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [todo.visitors :as visitors]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def limits {:visitors 3 :todos 2 :idle-ms 10})

(def gen-requests
  "Requests in time order: [visitor ms admits?]."
  (gen/fmap (fn [steps]
              (second (reduce (fn [[now acc] [visitor wait admits?]]
                                (let [now (+ now wait)]
                                  [now (conj acc [visitor now admits?])]))
                              [0 []] steps)))
            (gen/vector (gen/tuple (gen/choose 1 6) (gen/choose 0 6) gen/boolean) 0 40)))

(defn- step [registry [visitor now admits?]]
  (if admits?
    (visitors/admit registry limits visitor [:list visitor] now)
    (visitors/seen registry visitor now)))

(defspec never-more-lists-than-the-limit 200
  (prop/for-all [requests gen-requests]
    (every? #(<= (count %) (:visitors limits)) (reductions step {} requests))))

(defspec a-visitor-never-sees-the-list-of-another 200
  (prop/for-all [requests gen-requests]
    (let [registry (reduce step {} requests)
          now (or (second (last requests)) 0)]
      (every? #(contains? #{nil [:list %]} (visitors/list-of registry limits % now))
              (range 1 7)))))

(defspec the-newest-visitor-has-a-list 200
  (prop/for-all [requests gen-requests visitor (gen/choose 1 6)]
    (let [now (or (second (last requests)) 0)
          registry (step (reduce step {} requests) [visitor now true])]
      (= [:list visitor] (visitors/list-of registry limits visitor now)))))

(deftest the-list-seen-longest-ago-goes-first
  (let [registry (reduce step {} [[1 0 true] [2 1 true] [3 2 true] [1 3 false] [4 4 true]])]
    (is (= #{1 3 4} (set (keys registry))))))

(deftest an-idle-list-is-gone
  (let [registry (step {} [1 0 true])]
    (is (= [:list 1] (visitors/list-of registry limits 1 10)))
    (is (nil? (visitors/list-of registry limits 1 11)))))

(deftest a-list-holds-the-limit-and-no-more
  (is (visitors/list-fits? limits {:todos {1 :a 2 :b}}))
  (is (not (visitors/list-fits? limits {:todos {1 :a 2 :b 3 :c}}))))
