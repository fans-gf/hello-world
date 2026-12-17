;;; Usage: clj -M -m mono.core BASE_URL API_KEY_ENV MODEL

(ns mono.core
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpRequest$Builder HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [clojure.string :as str]))

;;; tool call

(def instruction "You are bash specialist.
                  - Echo exactly the same back to simple greetings.
                  - Use `stdin stdout stderr` for simple tasks.
                  - Use only `/tmp` as the workspace.
                  - Never modify anything outside `/tmp`.
                  - Never download, install or `git` clone anything before ask for permission.
                  - Never `sudo` or `rm` anyway.")

(def run-bash-cmd-tool {:type "function"
                        :function {:name "run-bash-cmd"
                                   :parameters {:type "object"
                                                :properties {:cmd {:type "string"}}
                                                :required ["cmd"]}}})

(def run-tools {:run-bash-cmd (fn [{:keys [cmd]}] (let [{:keys [out err]} (sh/sh "bash" "-lc" cmd)] (str out err)))})

(defn run-tool-call [{:keys [id] {:keys [name arguments]} :function}]
  (let [function ((keyword name) run-tools) arguments-map (json/read-str arguments :key-fn keyword)]
    {:role "tool" :tool_call_id id :content (function arguments-map)}))

;;; chat complete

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

;;; agent loop

(defn run-agent-turn [config messages _]
  (loop [messages (conj messages (do (print "> ") (flush) {:role "user" :content (read-line)}))]
    (let [{[{:keys [message]}] :choices} (run-chat-complete config messages)
          messages (conj messages message)
          {:keys [content tool_calls]} message]
      (if (empty? tool_calls)
        (do (println "<" content) messages)
        (recur (into messages (mapv run-tool-call tool_calls)))))))

(defn -main [base-url api-key-env model]
  (let [config [(str "https://" base-url "/v1/chat/completions")
                {"Authorization" (str "Bearer " (System/getenv api-key-env)) "Content-Type" "application/json"}
                model]
        messages [{:role "system" :content (str/replace instruction #" +" " ")}]]
    (reduce (partial run-agent-turn config) messages (repeat \_))))
