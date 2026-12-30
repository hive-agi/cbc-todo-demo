(ns todo.hosting
  "The app on a public address. Each visitor has their own list: a cookie
  names the visitor, and todo.server's handler answers over that visitor's
  store. A visitor gets a list with their first todo; until then they see an
  empty one that is not kept. The limits are todo.visitors/default-limits."
  (:require [clojure.string :as str]
            [org.httpkit.server :as http]
            [todo.core :as core]
            [todo.server :as server]
            [todo.visitors :as visitors])
  (:gen-class))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def max-body-bytes 8192)

;; ---------------------------------------------------------------- cookie

(def ^:private cookie-prefix "visitor=")

(defn- visitor-of
  "The visitor id in the Cookie header, or nil when there is no well-formed
  one."
  [req]
  (some->> (.split ^String (get-in req [:headers "cookie"] "") ";")
           (map str/trim)
           (some #(when (str/starts-with? % cookie-prefix)
                    (parse-uuid (subs % (count cookie-prefix)))))
           str))

(defn- with-visitor [response visitor {:keys [idle-ms]}]
  (assoc-in response [:headers "Set-Cookie"]
            (str cookie-prefix visitor "; Path=/; Max-Age=" (quot idle-ms 1000)
                 "; HttpOnly; Secure; SameSite=Lax")))

;; ---------------------------------------------------------------- headers

(def ^:private security-headers
  {"Content-Security-Policy" (str "default-src 'none'; style-src 'self'; script-src 'self'; "
                                  "connect-src 'self'; form-action 'self'; base-uri 'none'; "
                                  "frame-ancestors 'none'")
   "Referrer-Policy" "no-referrer"
   "X-Content-Type-Options" "nosniff"})

(defn- with-headers [{:keys [headers] :as response}]
  (let [asset? (contains? #{"text/css" "text/javascript"} (get headers "Content-Type"))]
    (assoc response :headers
           (merge security-headers
                  {"Cache-Control" (if asset? "public, max-age=300" "no-store")}
                  headers))))

;; ---------------------------------------------------------------- lists

(defn- new-list
  "A store that refuses to hold more todos than the limits allow."
  [limits]
  (atom (core/init) :validator #(visitors/list-fits? limits %)))

(defn- answer
  "The app's answer over `store`. A store that is full throws
  IllegalStateException and keeps its state."
  [store req]
  (try
    ((server/handler store) req)
    (catch IllegalStateException _
      (server/list-full req))))

(defn- answer-visitor
  "Answer a request over the visitor's list. A request that puts the first
  todo in a list makes its sender a visitor."
  [{:keys [registry limits clock new-visitor]} req]
  (let [now (clock)
        visitor (visitor-of req)]
    (if-let [store (visitors/list-of @registry limits visitor now)]
      (do (swap! registry visitors/seen visitor now)
          (answer store req))
      (let [store (new-list limits)
            response (answer store req)]
        (if (= (core/init) @store)
          response
          (let [visitor (new-visitor)]
            (swap! registry visitors/admit limits visitor store now)
            (with-visitor response visitor limits)))))))

(defn handler
  "Ring handler over a registry of lists. `:registry` is an atom, `:clock`
  answers the time in ms, `:new-visitor` a fresh visitor id."
  [{:keys [revision] :as host}]
  (fn [{:keys [uri] :as req}]
    (with-headers
      (if (= "/healthz" uri)
        {:status 200 :headers {"Content-Type" "text/plain"} :body (str "ok " revision "\n")}
        (answer-visitor host req)))))

;; ---------------------------------------------------------------- lifecycle

(defn start!
  "Start the hosted app. opts: :port (0 = any free port), :ip, :revision,
  :limits, :clock. Returns {:stop fn :port n :registry atom}."
  [{:keys [port ip revision limits clock]
    :or {port 8080 ip "0.0.0.0" revision "unknown"
         limits visitors/default-limits
         clock #(System/currentTimeMillis)}}]
  (let [registry (atom {})
        srv (http/run-server (handler {:registry registry :limits limits :clock clock
                                       :new-visitor #(str (random-uuid)) :revision revision})
                             {:port port :ip ip :max-body max-body-bytes
                              :legacy-return-value? false})]
    {:port (http/server-port srv)
     :registry registry
     :stop #(http/server-stop! srv)}))

(defn -main [& _]
  (let [{:keys [port]} (start! {:port (parse-long (or (System/getenv "PORT") "8080"))
                                :revision (or (System/getenv "SOURCE_REF") "unknown")})]
    (println (str "todo app on port " port))
    @(promise)))
