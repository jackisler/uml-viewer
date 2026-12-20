(ns uml-viewer.adapters.web
  "The browser viewer. handle is a pure step from one view state and one
  HTTP request to the next state and a response; serve! wires it to the
  JDK HTTP server with a single atom as the only writer."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [uml-viewer.adapters.svg :as svg]
            [uml-viewer.application.document :as document]
            [uml-viewer.application.events :as events]
            [uml-viewer.domain.hierarchy :as hierarchy])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress URLDecoder]
           [java.nio.charset StandardCharsets]))

;; State

(defn initial-state [path]
  (assoc (document/load-path path) :version 0 :selected-id nil))

(defn- bump [state]
  (update state :version (fnil inc 0)))

(defn- refresh
  "Reload the IR or metrics if either changed on disk."
  [state]
  (let [reloaded (document/maybe-reload state)]
    (if (identical? reloaded state) state (bump reloaded))))

(defn- in-view? [state id]
  (let [scene (:scene state)]
    (boolean (or (get (:class-by-id scene) id)
                 (get (:package-by-id scene) id)))))

(defn- view-change [state f]
  (bump (assoc (f state) :selected-id nil)))

;; Responses

(defn- respond [status content-type body]
  {:status status
   :headers {"Content-Type" (str content-type "; charset=utf-8")
             "Cache-Control" "no-store"}
   :body body})

(defn- describe-view [state]
  {:version (:version state)
   :title (or (get-in state [:doc :title]) (get-in state [:scene :diagram :title]))
   :path (:path state)
   :focus (mapv name (or (:focus state) []))
   :open-layer (some-> (:open-layer state) svg/id-attr)
   :proposal-id (some-> (:proposal-id state) svg/id-attr)
   :proposals (mapv (fn [p] {:id (svg/id-attr (:id p)) :name (:name p)})
                    (hierarchy/named-proposals (:doc state)))
   :declutter (name (or (:declutter state) :full))
   :selected (some-> (:selected-id state) svg/id-attr)
   :error (:error state)})

(defn- view-json [state]
  (respond 200 "application/json" (json/write-str (describe-view state))))

(defn- page []
  (respond 200 "text/html" (slurp (io/resource "uml_viewer/adapters/web/index.html"))))

(defn- bad-request [msg]
  (respond 400 "text/plain" msg))

;; Actions

(defn- with-id
  "Run `f` on an id the browser sent, if it names something in the view."
  [state query f]
  (let [id (some-> (get query "id") keyword)]
    (if (in-view? state id)
      (f id)
      {:state state :response (bad-request (str "not in view: " (get query "id")))})))

(defn- changed [state]
  {:state state :response (view-json state)})

(defn- act [state query]
  (case (get query "op")
    "select" (if (get query "id")
               (with-id state query #(changed (bump (assoc state :selected-id %))))
               (changed (bump (assoc state :selected-id nil))))
    "drill" (with-id state query #(changed (view-change state (fn [s] (events/drill s %)))))
    "back" (changed (view-change state events/back))
    "declutter" (changed (view-change state events/cycle-declutter))
    {:state state :response (bad-request (str "unknown op: " (get query "op")))}))

(defn handle
  "One request against the current view: {:state next-state :response ring-ish-map}."
  [state {:keys [method path query]}]
  (let [state (refresh state)]
    (case [method path]
      ["GET" "/"] {:state state :response (page)}
      ["GET" "/diagram.svg"] {:state state
                              :response (respond 200 "image/svg+xml"
                                                 (svg/render (:scene state)
                                                             {:selected (:selected-id state)}))}
      ["GET" "/state"] {:state state :response (view-json state)}
      ["POST" "/action"] (act state query)
      {:state state :response (respond 404 "text/plain" "not found")})))

;; HTTP adapter

(defn- decode [s]
  (URLDecoder/decode s StandardCharsets/UTF_8))

(defn parse-query [raw]
  (if (str/blank? raw)
    {}
    (into {}
          (map (fn [pair]
                 (let [[k v] (str/split pair #"=" 2)]
                   [(decode k) (decode (or v ""))])))
          (str/split raw #"&"))))

(defn- request-of [^HttpExchange ex]
  {:method (.getRequestMethod ex)
   :path (.getPath (.getRequestURI ex))
   :query (parse-query (.getRawQuery (.getRequestURI ex)))})

(defn- send! [^HttpExchange ex {:keys [status headers body]}]
  (let [bytes (.getBytes (str body) StandardCharsets/UTF_8)]
    (doseq [[k v] headers]
      (.set (.getResponseHeaders ex) k v))
    (.sendResponseHeaders ex status (count bytes))
    (with-open [out (.getResponseBody ex)]
      (.write out bytes))))

(defn- step!
  "Apply one request to the atom; the swap is the only write."
  [state-atom req]
  (let [response (volatile! nil)]
    (swap! state-atom (fn [s]
                        (let [{:keys [state] :as result} (handle s req)]
                          (vreset! response (:response result))
                          state)))
    @response))

(defn serve!
  "Serve `state-atom` on localhost:`port` (0 picks a free port).
  Returns the server; (.getAddress server) has the port."
  [state-atom port]
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" (int port)) 0)]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ ex]
                        (try
                          (send! ex (step! state-atom (request-of ex)))
                          (catch Exception e
                            (send! ex (respond 500 "text/plain" (str e))))))))
    (.start server)
    server))

;; Launch

(def default-port 8737)

(defn- port-of [flag]
  (let [s (subs flag (count "--port="))]
    (try
      (Integer/parseInt s)
      (catch NumberFormatException _
        (throw (IllegalArgumentException. (str "--port needs a number, got: " s)))))))

(defn parse-args
  "IR path (default: this project's own diagram), --port=N and --no-open."
  [args]
  (let [port-flag (some #(when (str/starts-with? % "--port=") %) args)
        path (first (remove #(str/starts-with? % "--") args))]
    {:path (or path "examples/uml-viewer.edn")
     :port (if port-flag (port-of port-flag) default-port)
     :open? (not (some #{"--no-open"} args))}))

(defn start!
  "Serve the IR at `path` and print its URL; open a browser unless told not to."
  [args]
  (let [{:keys [path port open?]} (parse-args args)
        server (serve! (atom (initial-state path)) port)
        url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/")]
    (println "UML viewer serving" path "at" url)
    (when open?
      (.start (ProcessBuilder. ["open" url])))
    server))
