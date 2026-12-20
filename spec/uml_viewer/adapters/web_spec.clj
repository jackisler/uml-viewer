(ns uml-viewer.adapters.web-spec
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [speclj.core :refer :all]
            [uml-viewer.adapters.style :as style]
            [uml-viewer.adapters.svg :as svg]
            [uml-viewer.adapters.web :as web]))

(def example "examples/uml-viewer.edn")

(defn- get-req [path & {:as query}]
  {:method "GET" :path path :query (or query {})})

(defn- action [op & {:as more}]
  {:method "POST" :path "/action" :query (merge {"op" op} more)})

(defn- run
  "Apply requests in order; return the last result."
  [state & reqs]
  (reduce (fn [{:keys [state]} req] (web/handle state req))
          {:state state}
          reqs))

(defn- body-json [result]
  (json/read-str (get-in result [:response :body]) :key-fn keyword))

(defn- svg-of [state]
  (get-in (web/handle state (get-req "/diagram.svg")) [:response :body]))

(describe "web/handle"
  (with-all start (web/initial-state example))

  (it "serves the viewer page"
    (let [{:keys [status headers body]} (:response (web/handle @start (get-req "/")))]
      (should= 200 status)
      (should-contain "text/html" (headers "Content-Type"))
      (should-contain "diagram.svg" body)))

  (it "serves the current diagram as SVG"
    (let [{:keys [status headers body]} (:response (web/handle @start (get-req "/diagram.svg")))]
      (should= 200 status)
      (should-contain "image/svg+xml" (headers "Content-Type"))
      (should (str/starts-with? body "<svg "))
      (should-contain ">Application<" body)))

  (it "describes the view as JSON"
    (let [st (body-json (web/handle @start (get-req "/state")))]
      (should= [] (:focus st))
      (should= "UML viewer" (:title st))
      (should (number? (:version st)))))

  (it "selects an element and lights it"
    (let [{:keys [state]} (run @start (action "select" "id" "application"))]
      (should= :application (:selected-id state))
      (should-contain (str "stroke=\"" (svg/rgb style/gold) "\"") (svg-of state))))

  (it "clears the selection when nothing is named"
    (let [{:keys [state]} (run @start
                               (action "select" "id" "application")
                               (action "select"))]
      (should-be-nil (:selected-id state))))

  (it "drills into a component and backs out again"
    (let [{:keys [state]} (run @start (action "drill" "id" "application"))]
      (should= [:application] (:focus state))
      (should-contain ">Document<" (svg-of state))
      (should= [] (:focus (:state (run state (action "back")))))))

  (it "clears the selection when the view changes"
    (let [{:keys [state]} (run @start
                               (action "select" "id" "application")
                               (action "drill" "id" "application"))]
      (should-be-nil (:selected-id state))))

  (it "bumps the version on every change, and only then"
    (let [v0 (:version @start)
          {:keys [state]} (run @start (action "select" "id" "engine"))]
      (should (> (:version state) v0))
      (should= (:version state)
               (:version (:state (run state (get-req "/state")))))))

  (it "answers an action with the new view description"
    (let [result (run @start (action "drill" "id" "application"))]
      (should= ["application"] (:focus (body-json result)))))

  (it "refuses to select or drill into an id that is not in the view"
    (doseq [op ["select" "drill"]]
      (let [{:keys [state response]} (run @start (action op "id" "no-such-thing"))]
        (should= 400 (:status response))
        (should= (:focus @start) (:focus state))
        (should-be-nil (:selected-id state)))))

  (it "cycles the declutter mode"
    (let [result (run @start (action "declutter"))]
      (should= "arrows" (:declutter (body-json result)))))

  (it "rejects an unknown action"
    (should= 400 (get-in (run @start (action "explode")) [:response :status])))

  (it "answers 404 for anything else"
    (should= 404 (get-in (web/handle @start (get-req "/nope")) [:response :status]))))

(describe "web/handle reloading"
  (with tmp (let [d (doto (io/file (System/getProperty "java.io.tmpdir")
                                   (str "uml-web-" (System/nanoTime)))
                      .mkdirs)
                  f (io/file d "diagram.edn")]
              (io/copy (io/file example) f)
              f))

  (it "picks up an edited IR file on the next request"
    (let [f @tmp
          start (web/initial-state (.getPath f))
          _ (spit f (str/replace (slurp f) "\"UML viewer\"" "\"Edited viewer\""))
          _ (.setLastModified f (+ 2000 (.lastModified f)))
          {:keys [state] :as result} (run start (get-req "/state"))]
      (should= "Edited viewer" (:title (body-json result)))
      (should (> (:version state) (:version start))))))

(describe "web/parse-query"
  (it "decodes pairs and tolerates a missing value"
    (should= {"op" "select" "id" "a b/c" "x" ""}
             (web/parse-query "op=select&id=a+b%2Fc&x")))

  (it "is empty for no query"
    (should= {} (web/parse-query nil))))

(describe "web/serve!"
  (it "answers over HTTP from the shared state"
    (let [state (atom (web/initial-state example))
          server (web/serve! state 0)
          port (.getPort (.getAddress server))
          client (java.net.http.HttpClient/newHttpClient)
          send (fn [method path]
                 (.send client
                        (-> (java.net.http.HttpRequest/newBuilder
                              (java.net.URI. (str "http://127.0.0.1:" port path)))
                            (.method method (java.net.http.HttpRequest$BodyPublishers/noBody))
                            .build)
                        (java.net.http.HttpResponse$BodyHandlers/ofString)))]
      (try
        (let [r (send "POST" "/action?op=drill&id=application")]
          (should= 200 (.statusCode r))
          (should-contain "\"focus\":[\"application\"]" (.body r))
          (should= [:application] (:focus @state))
          (should-contain ">Document<" (.body (send "GET" "/diagram.svg"))))
        (finally
          (.stop server 0))))))

(describe "web/parse-args"
  (it "defaults to the project's own diagram on the default port, opening a browser"
    (should= {:path "examples/uml-viewer.edn" :port web/default-port :open? true}
             (web/parse-args [])))

  (it "reads the path, --port and --no-open in any order"
    (should= {:path "doc/arch.edn" :port 9000 :open? false}
             (web/parse-args ["--no-open" "doc/arch.edn" "--port=9000"])))

  (it "refuses a port that is not a number"
    (should-throw IllegalArgumentException (web/parse-args ["--port=http"]))))
