;;; Usage: clj -M -m mono.core URL API_KEY MODEL ;;;

(ns mono.core
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpRequest$Builder HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json] [clojure.java.shell :as sh] [clojure.string :as str]))

;;; tool call ;;;

(def run-bash-cmd-tool {:type "function"
                        :function {:name "run-bash-cmd"
                                   :parameters {:type "object" :properties {:cmd {:type "string"}} :required ["cmd"]}}})

(def run-tools {:run-bash-cmd (fn [{:keys [cmd]}] (let [{:keys [out err]} (sh/sh "bash" "-lc" cmd)] (str out err)))})

(defn run-tool-call [{:keys [id] {:keys [name arguments]} :function}]
  (let [function ((keyword name) run-tools) arguments (json/read-str arguments :key-fn keyword)]
    {:role "tool" :tool_call_id id :content (function arguments)}))

;;; chat complete ;;;

(defonce client (.build (HttpClient/newBuilder)))

(defn run-chat-complete [[url req-headers-extra model] messages]
  (let [req-body {:model model :tools [run-bash-cmd-tool] :messages messages}
        req-body-str (json/write-str req-body :escape-slash false)
        req (-> (reduce-kv HttpRequest$Builder/.header (HttpRequest/newBuilder (URI/create url)) req-headers-extra)
                (.POST (HttpRequest$BodyPublishers/ofString req-body-str))
                .build)
        resp (.send client req (HttpResponse$BodyHandlers/ofString))
        resp-body-str (.body resp)]
    (json/read-str resp-body-str :key-fn keyword)))

;;; agent loop ;;;

(defn user-input [] (print "> ") (flush) {:role "user" :content (read-line)})

(defn run-agent-turn [config messages _]
  (loop [messages (conj messages (user-input))]
    (let [{[{:keys [message]}] :choices} (run-chat-complete config messages)
          messages (conj messages message)
          {:keys [content tool_calls]} message]
      (if (empty? tool_calls)
        (do (println "<" content) messages)
        (recur (into messages (mapv run-tool-call tool_calls)))))))

(defn build-config [[url api-key model]] [url {"Authorization" (str "Bearer " api-key) "Content-Type" "application/json"} model])

(def -main #(reduce (partial run-agent-turn (build-config %&)) [] (repeat \_)))
