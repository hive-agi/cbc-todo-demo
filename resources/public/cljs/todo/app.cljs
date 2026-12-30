(ns todo.app
  "Browser page that runs the SAME core as the server. Each command is
  stepped locally by the core, then sent to POST /api/step; the page shows
  the server's list and flags any disagreement between the two results.
  No guard, no update, no filter here: only render and send."
  (:require [cljs.reader :as edn]
            [clojure.string :as str]
            [todo.core :as core]
            [todo.wire :as wire]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defonce model (atom nil))
(defonce ui (atom {:filter :all :notice nil :agree 0 :disagree 0}))

(defn- esc [s]
  (-> (str s) (str/replace "&" "&amp;") (str/replace "<" "&lt;")
      (str/replace ">" "&gt;") (str/replace "\"" "&quot;")))

(defn- fetch-edn [method url body]
  (-> (js/fetch url (clj->js (cond-> {:method method :headers {"Content-Type" "application/edn"}}
                               body (assoc :body body))))
      (.then #(.text %))
      (.then edn/read-string)))

(declare render!)

(defn- compare! [{:keys [state result]} resp]
  (let [agree? (and (= result (:result resp))
                    (= (core/visible state :all) (:todos resp)))]
    (if agree?
      (reset! model state)
      (-> (fetch-edn "GET" "/api/state" nil)
          (.then (fn [s] (reset! model s) (render!)))))
    (swap! ui #(-> %
                   (update (if agree? :agree :disagree) inc)
                   (assoc :notice (when-let [r (:refused result)]
                                    (str "refused: " (name r))))))))

(defn- send! [cmd]
  (let [stepped (core/step @model cmd)]
    (-> (fetch-edn "POST" "/api/step" (pr-str cmd))
        (.then (fn [{:keys [error] :as resp}]
                 (if error
                   (swap! ui assoc :notice (str "not done: " (name error)))
                   (compare! stepped resp))
                 (render!))))))

(defn- row [{:keys [id title done?]}]
  (str "<li class=\"" (if done? "done" "open") "\">"
       "<button data-op=toggle data-id=" id ">" (if done? "&#9745;" "&#9744;") "</button> "
       "<span class=title>" (esc title) "</span> "
       "<input id=t" id " value=\"" (esc title) "\" size=20>"
       "<button data-op=rename data-id=" id ">rename</button> "
       "<button data-op=delete data-id=" id ">delete</button></li>"))

(defn render! []
  (let [{:keys [filter notice agree disagree]} @ui
        el (js/document.getElementById "app")]
    (set! (.-innerHTML el)
          (str (when notice (str "<p class=notice>" (esc notice) "</p>"))
               "<p><input id=new placeholder=\"what needs doing\" size=30>"
               "<button data-op=add>add</button></p>"
               "<p class=filters>show: "
               (str/join " | " (for [f wire/filter-order]
                                 (if (= f filter) (str "<b>" (name f) "</b>")
                                     (str "<a href=# data-filter=" (name f) ">" (name f) "</a>"))))
               " &middot; " (core/open-count @model) " open</p>"
               "<ul>" (apply str (map row (core/visible @model filter))) "</ul>"
               "<p class=check>browser core vs server: " agree " agree, " disagree " disagree</p>"))))

(defn- on-click [e]
  (let [t (.-target e)
        op (.getAttribute t "data-op")
        id (some-> (.getAttribute t "data-id") js/parseInt)
        f (.getAttribute t "data-filter")]
    (cond
      f (do (.preventDefault e) (swap! ui assoc :filter (keyword f)) (render!))
      (= op "add") (send! {:op :add :title (.-value (js/document.getElementById "new"))})
      (= op "rename") (send! {:op :rename :id id
                              :title (.-value (js/document.getElementById (str "t" id)))})
      (#{"toggle" "delete"} op) (send! {:op (keyword op) :id id}))))

(defn ^:export main []
  (.addEventListener (js/document.getElementById "app") "click" on-click)
  (-> (fetch-edn "GET" "/api/state" nil)
      (.then (fn [s] (reset! model s) (render!)))))
