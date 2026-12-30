(ns todo.hosting-test
  "The hosted app through a real http-kit server: one list per visitor, the
  limits, and requests that are not well formed."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [org.httpkit.client :as client]
            [todo.hosting :as hosting]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:dynamic *host* nil)
(def time-now (atom 0))

(def limits {:visitors 3 :todos 2 :idle-ms 60000})

(use-fixtures :each
  (fn [t]
    (reset! time-now 0)
    (let [host (hosting/start! {:port 0 :ip "127.0.0.1" :revision "abc" :limits limits
                                :clock #(deref time-now)})]
      (try (binding [*host* host] (t))
           (finally ((:stop host)))))))

(defn- req [method path & [{:keys [body cookie content-type]}]]
  @(client/request {:method method :url (str "http://127.0.0.1:" (:port *host*) path)
                    :body body :follow-redirects false :as :text
                    :headers (cond-> {"Content-Type" (or content-type "application/edn")}
                               cookie (assoc "Cookie" cookie))}))

(defn- cookie-of [response]
  (some-> (get-in response [:headers :set-cookie]) (str/split #";") first))

(defn- step [cookie cmd]
  (let [response (req :post "/api/step" {:cookie cookie :body (pr-str cmd)})]
    (assoc response :edn (edn/read-string (:body response)))))

(defn- titles [cookie]
  (mapv :title (:todos (edn/read-string (:body (req :get "/api/todos" {:cookie cookie}))))))

(defn- new-visitor
  "The cookie of a visitor who has added one todo."
  [title]
  (cookie-of (step nil {:op :add :title title})))

(deftest each-visitor-has-their-own-list
  (let [ann (new-visitor "milk") bob (new-visitor "bread")]
    (is (not= ann bob))
    (step ann {:op :add :title "eggs"})
    (is (= ["milk" "eggs"] (titles ann)))
    (is (= ["bread"] (titles bob)))
    (is (= [] (titles nil)) "a visitor without a cookie sees an empty list")))

(deftest a-list-starts-with-the-first-todo
  (is (nil? (cookie-of (req :get "/"))))
  (is (nil? (cookie-of (step nil {:op :add :title "  "}))))
  (is (= {} @(:registry *host*)))
  (testing "the cookie is not readable by scripts and is sent over https only"
    (let [set-cookie (get-in (step nil {:op :add :title "milk"}) [:headers :set-cookie])]
      (is (every? #(str/includes? set-cookie %) ["HttpOnly" "Secure" "SameSite=Lax"])))))

(deftest a-cookie-that-names-no-visitor-gives-an-empty-list
  (new-visitor "milk")
  (doseq [cookie ["visitor=1" "visitor=" "other=x" "visitor=00000000-0000-0000-0000-000000000000"]]
    (is (= [] (titles cookie)) cookie)))

(deftest a-full-list-refuses-a-todo-and-still-lets-one-go
  (let [ann (new-visitor "milk")]
    (step ann {:op :add :title "eggs"})
    (is (= [409 {:error :list-full}] ((juxt :status :edn) (step ann {:op :add :title "tea"}))))
    (is (= ["milk" "eggs"] (titles ann)))
    (let [response (req :post "/cmd" {:cookie ann :body "op=add&title=tea"
                                      :content-type "application/x-www-form-urlencoded"})
          page (req :get (get-in response [:headers :location]) {:cookie ann})]
      (is (= 303 (:status response)))
      (is (str/includes? (:body page) "list full")))
    (is (= {:ok true :id 1} (get-in (step ann {:op :delete :id 1}) [:edn :result])))
    (is (= 200 (:status (step ann {:op :add :title "tea"}))))))

(deftest the-lists-of-visitors-who-left-make-room
  (let [ann (new-visitor "milk")]
    (reset! time-now (inc (:idle-ms limits)))
    (is (= [] (titles ann)))
    (dotimes [i 5] (new-visitor (str "todo " i)))
    (is (= (:visitors limits) (count @(:registry *host*))))))

(deftest requests-that-are-not-well-formed
  (is (= 400 (:status (req :post "/api/step" {:body "{:op"}))))
  (is (= 303 (:status (req :post "/cmd" {:body "op=add&title=%zz"}))))
  (is (= 413 (:status (req :post "/api/step" {:body (apply str (repeat (inc hosting/max-body-bytes) "x"))}))))
  (is (= {} @(:registry *host*))))

(deftest every-answer-carries-the-headers
  (doseq [path ["/" "/public/app.html" "/public/style.css" "/nope" "/healthz"]
          :let [{:keys [headers]} (req :get path)]]
    (is (str/includes? (:content-security-policy headers "") "default-src 'none'") path)
    (is (= "nosniff" (:x-content-type-options headers)) path))
  (is (= "public, max-age=300" (get-in (req :get "/public/style.css") [:headers :cache-control])))
  (is (= "no-store" (get-in (req :get "/") [:headers :cache-control]))))

(deftest healthz-names-the-revision
  (is (= "ok abc\n" (:body (req :get "/healthz")))))
