(ns todo.wire
  "Request and response shapes of the HTTP API and the HTML forms.
  Only shape: no guard, no state update, no filter. Whether a command is
  allowed is the core's answer, never the wire's."
  (:require [clojure.string :as str]
            [malli.core :as m]
            #?(:clj [todo.refined :refer [spec-enum]])
            #?(:clj [clojure.edn :as edn]
               :cljs [cljs.reader :as edn]))
  #?(:cljs (:require-macros [todo.refined :refer [spec-enum]])))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; ---------------------------------------------------------------- shapes

(def ops
  "The four commands. Written here by hand: the machine of todo.model has no
  command type to derive them from (its transitions are per slot)."
  #{:add :toggle :rename :delete})

(def filter-order
  "The filters in the order the pages show them, read from the type
  :todo/filter of todo.trees (the domain of the `shown` tree)."
  (spec-enum :todo/filter))

(def filters (set filter-order))

(def Command
  "A command as it crosses the wire. Titles are any string: a blank title is
  well formed here and refused by the core."
  [:multi {:dispatch :op}
   [:add    [:map [:op [:= :add]] [:title :string]]]
   [:toggle [:map [:op [:= :toggle]] [:id :int]]]
   [:rename [:map [:op [:= :rename]] [:id :int] [:title :string]]]
   [:delete [:map [:op [:= :delete]] [:id :int]]]])

(def Filter (into [:enum] (sort filters)))

(def Todo [:map [:id :int] [:title :string] [:done? :boolean]])

(def StepResponse
  "Body of POST /api/step: the core's result, verbatim, plus the list the
  core makes visible under :all after the step."
  [:map [:result [:or [:map [:refused :keyword]] [:map-of :keyword :any]]]
   [:todos [:vector Todo]]])

(def TodosResponse [:map [:filter Filter] [:todos [:vector Todo]]])

(def ErrorResponse [:map [:error :keyword] [:detail {:optional true} :any]])

(def valid-command? (m/validator Command))

;; ---------------------------------------------------------------- EDN

(defn read-edn [s]
  (try {:ok (edn/read-string s)}
       (catch #?(:clj Exception :cljs :default) _ {:error :unreadable-edn})))

(defn write-edn [x] (pr-str x))

(defn decode-command
  "EDN text -> {:ok command} | {:error kw :detail ...}. Shape only."
  [text]
  (let [{:keys [ok error]} (read-edn (or text ""))]
    (cond error {:error error}
          (valid-command? ok) {:ok ok}
          :else {:error :malformed-command :detail (pr-str ok)})))

(defn decode-filter
  "Query value (string or nil) -> filter keyword, :all when absent.
  Returns nil for an unknown name."
  [s]
  (if (str/blank? s) :all (filters (keyword s))))

;; ---------------------------------------------------------------- forms

(defn- url-decode
  "The decoded text, or nil when `s` is not url-encoded text."
  [s]
  (try #?(:clj (java.net.URLDecoder/decode ^String s "UTF-8")
          :cljs (js/decodeURIComponent (str/replace s "+" " ")))
       (catch #?(:clj IllegalArgumentException :cljs :default) _ nil)))

(defn url-encode [s]
  #?(:clj (java.net.URLEncoder/encode (str s) "UTF-8")
     :cljs (js/encodeURIComponent (str s))))

(defn parse-urlencoded
  "a=1&b=x+y -> {\"a\" \"1\" \"b\" \"x y\"}"
  [s]
  (->> (str/split (or s "") #"&")
       (remove str/blank?)
       (map #(let [[k v] (str/split % #"=" 2)] [(url-decode k) (url-decode (or v ""))]))
       (into {})))

(defn- parse-int [s]
  #?(:clj (try (Long/parseLong (str/trim (str s))) (catch Exception _ nil))
     :cljs (let [n (js/parseInt s 10)] (when-not (js/isNaN n) n))))

(defn form->command
  "HTML form fields -> {:ok command} | {:error kw}. Shape only."
  [fields]
  (let [op (keyword (get fields "op" ""))
        cmd (cond-> {:op op}
              (#{:toggle :rename :delete} op) (assoc :id (parse-int (get fields "id")))
              (#{:add :rename} op) (assoc :title (get fields "title" "")))]
    (if (valid-command? cmd)
      {:ok cmd}
      {:error :malformed-command})))
