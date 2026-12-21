(ns uml-viewer.main.web
  "Entry point for the browser viewer: clj -M:web [ir.edn] [--port=N] [--no-open]."
  (:require [uml-viewer.adapters.web :as web]
            [uml-viewer.domain.log :as log]))

(defn -main [& args]
  (log/install-exception-log!)
  (try
    (web/start! args)
    @(promise)
    (catch Throwable t
      (log/log-exception! t "web/start!")
      (binding [*out* *err*] (println (.getMessage t)))
      (System/exit 1))))
