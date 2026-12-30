(ns todo.server
  "HTTP layer: http-kit, one in-memory atom. Every handler only decodes the
  request (todo.wire), calls the core (step / visible), and encodes the answer.
  No guard, no state update and no filter lives here."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [org.httpkit.server :as http]
            [todo.core :as core]
            [todo.wire :as wire])
  (:gen-class))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; ---------------------------------------------------------------- state

(defn new-store [] (atom (core/init)))

(defn run-command!
  "Apply one command to the store through the core. Returns the core's result."
  [store cmd]
  (locking store
    (let [{:keys [state result]} (core/step @store cmd)]
      (reset! store state)
      result)))

;; ---------------------------------------------------------------- encoding

(defn- edn-response [status body]
  {:status status
   :headers {"Content-Type" "application/edn; charset=utf-8"}
   :body (wire/write-edn body)})

(defn- body-text [req]
  (when-let [b (:body req)] (slurp b :encoding "UTF-8")))

(defn- query-params [req] (wire/parse-urlencoded (:query-string req)))

(defn- esc [s]
  (-> (str s)
      (str/replace "&" "&amp;") (str/replace "<" "&lt;")
      (str/replace ">" "&gt;") (str/replace "\"" "&quot;")))

;; ---------------------------------------------------------------- page

(def list-full-notice "list full: delete a todo first")

(def notices
  "Every notice the page can show. The text of a notice comes back in the
  address (?msg=...), so any other text there is ignored."
  #{"refused: blank" "refused: too-long" "refused: unknown-id"
    "malformed request: malformed-command" list-full-notice})

(def proof-counts
  "What the page says is proven. todo.server-test compares the numbers with the
  committed certificates."
  {:side-conditions 28 :machine-obligations 364 :machine-ids 3})

(def ^:private about
  (let [{:keys [side-conditions machine-obligations machine-ids]} proof-counts]
    (str "<section class=about><h2>What is proven here</h2>"
         "<p>Is this title valid? Does this todo exist? What does a toggle do? Which "
         "todos does a filter show? The functions that decide this were not written by "
         "hand. They are generated from a specification, and a small proof checker, the "
         "kernel, accepted a proof for each of their " side-conditions " side conditions.</p>"
         "<p>The list is also a state machine. Its rules, for example that an id is never "
         "used twice, have " machine-obligations " more proofs. They cover a list with "
         machine-ids " ids and any number of steps.</p>"
         "<p>The rest is tested, not proven: the code that keeps the list, the server and "
         "this page.</p></section>")))

(defn- todo-row [{:keys [id title done?]} filter]
  (str "<li class=\"" (if done? "done" "open") "\">"
       "<form method=post action=/cmd class=inline>"
       "<input type=hidden name=op value=toggle><input type=hidden name=id value=" id ">"
       "<input type=hidden name=filter value=" (name filter) ">"
       "<button title=toggle>" (if done? "&#9745;" "&#9744;") "</button></form> "
       "<span class=title>" (esc title) "</span> "
       "<form method=post action=/cmd class=inline>"
       "<input type=hidden name=op value=rename><input type=hidden name=id value=" id ">"
       "<input type=hidden name=filter value=" (name filter) ">"
       "<input name=title value=\"" (esc title) "\" size=20><button>rename</button></form> "
       "<form method=post action=/cmd class=inline>"
       "<input type=hidden name=op value=delete><input type=hidden name=id value=" id ">"
       "<input type=hidden name=filter value=" (name filter) ">"
       "<button>delete</button></form></li>"))

(defn render-page
  "The page: what the core makes visible under the filter, plus forms."
  [state filter notice]
  (let [todos (core/visible state filter)
        open-n (core/open-count state)]
    (str "<!doctype html><html lang=en><head><meta charset=utf-8><title>CbC todo</title>"
         "<meta name=viewport content=\"width=device-width, initial-scale=1\">"
         "<link rel=stylesheet href=/public/style.css></head><body>"
         "<h1>CbC todo</h1>"
         "<p>A todo list that is correct by construction. "
         "<a href=/public/app.html>The same code in your browser</a></p>"
         (when notice (str "<p class=notice>" (esc notice) "</p>"))
         "<form method=post action=/cmd><input type=hidden name=op value=add>"
         "<input type=hidden name=filter value=" (name filter) ">"
         "<input name=title placeholder=\"what needs doing\" autofocus size=30>"
         "<button>add</button></form>"
         "<p class=filters>show: "
         (str/join " | " (for [f wire/filter-order]
                           (if (= f filter)
                             (str "<b>" (name f) "</b>")
                             (str "<a href=\"/?filter=" (name f) "\">" (name f) "</a>"))))
         " &middot; " open-n " open</p>"
         "<ul>" (apply str (map #(todo-row % filter) todos)) "</ul>"
         about "</body></html>")))

(defn- html-response [status html]
  {:status status :headers {"Content-Type" "text/html; charset=utf-8"} :body html})

;; ---------------------------------------------------------------- handlers

(defn- handle-page [store req]
  (let [qp (query-params req)
        f (wire/decode-filter (get qp "filter"))]
    (if f
      (html-response 200 (render-page @store f (notices (get qp "msg"))))
      (html-response 400 "unknown filter"))))

(defn- see-page [filter msg]
  {:status 303
   :headers {"Location" (str "/?filter=" (name filter)
                             (when msg (str "&msg=" (wire/url-encode msg))))}
   :body ""})

(defn- handle-form-command [store req]
  (let [fields (wire/parse-urlencoded (body-text req))
        f (or (wire/decode-filter (get fields "filter")) :all)
        {:keys [ok error]} (wire/form->command fields)
        result (when ok (run-command! store ok))]
    (see-page f (cond error (str "malformed request: " (name error))
                      (:refused result) (str "refused: " (name (:refused result)))))))

(defn list-full
  "The answer to a request whose store may not grow."
  [{:keys [uri]}]
  (if (= "/cmd" uri)
    (see-page :all list-full-notice)
    (edn-response 409 {:error :list-full})))

(defn- handle-api-step [store req]
  (let [{:keys [ok error detail]} (wire/decode-command (body-text req))]
    (if ok
      (let [result (run-command! store ok)]
        (edn-response 200 {:result result :todos (core/visible @store :all)}))
      (edn-response 400 (cond-> {:error error} detail (assoc :detail detail))))))

(defn- handle-api-todos [store req]
  (if-let [f (wire/decode-filter (get (query-params req) "filter"))]
    (edn-response 200 {:filter f :todos (core/visible @store f)})
    (edn-response 400 {:error :unknown-filter})))

(def static-files
  "The files under resources/public that are served, with their type."
  {"app.html" "text/html; charset=utf-8"
   "start.js" "text/javascript"
   "style.css" "text/css"})

(defn- handle-static [req]
  (let [path (subs (:uri req) (count "/public/"))]
    (if-let [content-type (static-files path)]
      {:status 200
       :headers {"Content-Type" content-type}
       :body (slurp (io/resource (str "public/" path)))}
      {:status 404 :body "not found"})))

(def app-js-file
  "Output of the ClojureScript build of resources/public/cljs (see README)."
  "target/cljs/app.js")

(defn- handle-app-js []
  (let [f (io/file app-js-file)]
    (if (.exists f)
      {:status 200 :headers {"Content-Type" "text/javascript"} :body (slurp f)}
      {:status 404 :body "app.js not built"})))

(defn handler
  "Ring handler over one store."
  [store]
  (fn [{:keys [request-method uri] :as req}]
    (cond
      (and (= :get request-method) (= "/" uri)) (handle-page store req)
      (and (= :post request-method) (= "/cmd" uri)) (handle-form-command store req)
      (and (= :post request-method) (= "/api/step" uri)) (handle-api-step store req)
      (and (= :get request-method) (= "/api/todos" uri)) (handle-api-todos store req)
      (and (= :get request-method) (= "/api/state" uri)) (edn-response 200 @store)
      (and (= :get request-method) (= "/app.js" uri)) (handle-app-js)
      (and (= :get request-method) (str/starts-with? uri "/public/")) (handle-static req)
      :else (edn-response 404 {:error :not-found}))))

;; ---------------------------------------------------------------- lifecycle

(defn start!
  "Start a server. opts: :port (0 = any free port), :store. Returns
  {:stop fn :port n :store atom}."
  ([] (start! {}))
  ([{:keys [port store] :or {port 8790}}]
   (let [store (or store (new-store))
         srv (http/run-server (handler store)
                              {:port port :ip "127.0.0.1" :legacy-return-value? false})]
     {:server srv
      :port (http/server-port srv)
      :store store
      :stop #(http/server-stop! srv)})))

(defn -main [& [port]]
  (let [{:keys [port]} (start! {:port (if port (Long/parseLong port) 8790)})]
    (println (str "todo server on http://127.0.0.1:" port "/"))
    @(promise)))
