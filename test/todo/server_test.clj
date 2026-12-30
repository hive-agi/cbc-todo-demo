(ns todo.server-test
  "The HTTP layer through a real http-kit server on a free port: routes,
  decoding errors, the page and its forms."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [org.httpkit.client :as client]
            [todo.model :as model]
            [todo.server :as server]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:dynamic *srv* nil)

(use-fixtures :each
  (fn [t]
    (let [srv (server/start! {:port 0})]
      (try (binding [*srv* srv] (t))
           (finally ((:stop srv)))))))

(defn- url [path] (str "http://127.0.0.1:" (:port *srv*) path))

(defn- req [method path & [body headers]]
  @(client/request {:method method :url (url path) :body body
                    :headers (merge {"Content-Type" "application/edn"} headers)
                    :follow-redirects false :as :text}))

(defn- api-step [cmd]
  (let [r (req :post "/api/step" (pr-str cmd))]
    (assoc r :edn (edn/read-string (:body r)))))

(defn- form [fields]
  (req :post "/cmd"
       (str/join "&" (for [[k v] fields] (str k "=" (java.net.URLEncoder/encode (str v) "UTF-8"))))
       {"Content-Type" "application/x-www-form-urlencoded"}))

(deftest api-step-round-trip
  (let [r (api-step {:op :add :title "milk"})]
    (is (= 200 (:status r)))
    (is (= [{:id 1 :title "milk" :done? false}] (get-in r [:edn :todos]))))
  (testing "a refusal is a 200 carrying the core's {:refused reason}"
    (let [r (api-step {:op :toggle :id 99})]
      (is (= 200 (:status r)))
      (is (contains? (get-in r [:edn :result]) :refused)))))

(deftest malformed-requests-are-400-and-reach-no-core
  (is (= 400 (:status (req :post "/api/step" "{:op :add"))))
  (is (= 400 (:status (req :post "/api/step" (pr-str {:op :fly})))))
  (is (= 400 (:status (req :post "/api/step" (pr-str {:op :toggle :id "x"})))))
  (is (= 400 (:status (req :get "/api/todos?filter=bogus"))))
  (is (= 404 (:status (req :get "/nope"))))
  (is (= [] (:todos (edn/read-string (:body (req :get "/api/todos")))))))

(deftest api-todos-filter
  (api-step {:op :add :title "a"})
  (api-step {:op :add :title "b"})
  (api-step {:op :toggle :id 1})
  (let [ids (fn [f] (mapv :id (:todos (edn/read-string (:body (req :get (str "/api/todos?filter=" f))))))) ]
    (is (= [1 2] (ids "all")))
    (is (= [2] (ids "open")))
    (is (= [1] (ids "done")))))

(deftest page-and-forms-drive-the-five-operations
  (is (= 200 (:status (req :get "/"))))
  (is (= 303 (:status (form {"op" "add" "title" "buy <bread>" "filter" "all"}))))
  (let [page (:body (req :get "/"))]
    (is (str/includes? page "buy &lt;bread&gt;") "titles are escaped"))
  (form {"op" "toggle" "id" "1" "filter" "all"})
  (is (str/includes? (:body (req :get "/?filter=done")) "buy &lt;bread&gt;"))
  (is (not (str/includes? (:body (req :get "/?filter=open")) "buy &lt;bread&gt;")))
  (form {"op" "rename" "id" "1" "title" "buy rolls" "filter" "all"})
  (is (str/includes? (:body (req :get "/")) "buy rolls"))
  (testing "a refused form command redirects with the core's reason"
    (let [r (form {"op" "add" "title" "   " "filter" "all"})]
      (is (= 303 (:status r)))
      (is (str/includes? (get-in r [:headers :location]) "msg=refused"))))
  (form {"op" "delete" "id" "1" "filter" "all"})
  (is (not (str/includes? (:body (req :get "/")) "buy rolls"))))

(deftest api-state-is-the-stored-state
  (api-step {:op :add :title "a"})
  (is (= @(:store *srv*) (edn/read-string (:body (req :get "/api/state"))))))

(deftest only-the-listed-static-files-are-served
  (doseq [f (keys server/static-files)]
    (is (= 200 (:status (req :get (str "/public/" f)))) f))
  (doseq [f ["" "../todo/server.clj" "cljs/todo/app.cljs"]]
    (is (= 404 (:status (req :get (str "/public/" f)))) f)))

(deftest the-page-shows-its-own-notices-and-no-other-text
  (is (str/includes? (:body (req :get "/?msg=refused%3A+blank")) "class=notice"))
  (is (not (str/includes? (:body (req :get "/?msg=call+this+number")) "call this number"))))

(deftest text-that-is-not-url-encoded-is-a-malformed-request
  (let [r (req :post "/cmd" "op=add&title=%zz")]
    (is (= 303 (:status r)))
    (is (str/includes? (get-in r [:headers :location]) "msg=malformed")))
  (let [handle (server/handler (server/new-store))]
    (is (= 200 (:status (handle {:request-method :get :uri "/" :query-string "msg=%zz"}))))))

(deftest the-page-states-the-number-of-committed-proofs
  (let [files (fn [dir] (count (filter #(.isFile ^java.io.File %)
                                       (.listFiles (io/file "resources/evidence" dir)))))
        page (:body (req :get "/"))]
    (is (= server/proof-counts {:side-conditions (files "certs")
                                :machine-obligations (files "machine-certs")
                                :machine-ids (count model/slots)}))
    (is (every? #(str/includes? page (str % " ")) (vals server/proof-counts)))))
