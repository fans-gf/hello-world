;;; Mono, the nano agent loop on chat completions endpoints.
;;; Usage: clj -M -m mono BASE_URL API_KEY_ENV MODEL

(ns mono
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]))

(def run-bash-cmd-schema {:type "function"
                          :function {:name "run-bash-cmd"
                                     :parameters {:type "object"
                                                  :properties {:cmd {:type "string"}}
                                                  :required ["cmd"]}}})

(def tools {:run-bash-cmd (fn [{:keys [cmd]}]
                            (let [{:keys [out err]} (sh/sh "bash" "-lc" cmd)]
                              (str out err)))})

(defn run-tool-call [{:keys [id]
                      {:keys [name arguments]} :function}]
  (let [function ((keyword name) tools)
        arguments-map (json/read-str arguments :key-fn keyword)]
    {:role "tool"
     :tool_call_id id
     :content (function arguments-map)}))

(defonce client (.build (HttpClient/newBuilder)))

(defn run-chat-complete [[base-url api-key-env model] messages]
  (let [api-key (System/getenv api-key-env)]
    (when (nil? api-key)
      (System/exit 2))
    (let [req-body {:model model
                    :tools [run-bash-cmd-schema]
                    :messages messages}
          req-body-str (json/write-str req-body :escape-slash false)
          req (-> (HttpRequest/newBuilder (URI/create (str "https://" base-url "/v1/chat/completions")))
                  (.header "Authorization" (str "Bearer " api-key))
                  (.header "Content-Type" "application/json")
                  (.POST (HttpRequest$BodyPublishers/ofString req-body-str))
                  (.build))
          resp (.send client req (HttpResponse$BodyHandlers/ofString))
          resp-body-str (.body resp)]
      (json/read-str resp-body-str :key-fn keyword))))

(defn input []
  (print "> ")
  (flush)
  (read-line))

(defn output [content messages]
  (println "<" content)
  messages)

(defn run-agent-turn [args messages _]
  (loop [messages (conj messages {:role "user" :content (input)})]
    (let [{[{:keys [message]}] :choices} (run-chat-complete args messages)
          messages (conj messages message)
          {:keys [content tool_calls]} message]
      (if (empty? tool_calls)
        (output content messages)
        (recur (into messages (mapv run-tool-call tool_calls)))))))

(defn -main [& args]
  (reduce (partial run-agent-turn args)
          [{:role "system" :content "Your are bash specialist."}]
          (repeat \_)))
