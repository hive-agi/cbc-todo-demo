(ns build
  "The jar of the hosted app, target/todo-cbc.jar, with todo.hosting as main.
  Compiling todo.core checks the committed evidence, so a tree without a
  current proof fails this build."
  (:require [clojure.tools.build.api :as b]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def class-dir "target/classes")
(def jar-file "target/todo-cbc.jar")

(defn uber [_]
  (let [basis (b/create-basis {:project "deps.edn"})]
    (b/delete {:path class-dir})
    (b/copy-dir {:src-dirs ["resources/public"] :target-dir (str class-dir "/public")
                 :include "*.{css,html,js}"})
    (b/copy-file {:src "resources/todo/requirements.edn"
                  :target (str class-dir "/todo/requirements.edn")})
    (b/compile-clj {:basis basis :src-dirs ["src"] :class-dir class-dir
                    :ns-compile '[todo.hosting]})
    (b/uber {:basis basis :class-dir class-dir :uber-file jar-file :main 'todo.hosting})
    {:jar jar-file}))
