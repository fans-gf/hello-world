;;; Run "nono", the single turn agent loop on chat completions endpoints.
;;; 
;;; Usage: clj -M -m nono PROMPT BASE_URL API_KEY_ENV MODEL

(ns nono
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]))

(declare chat client instruction run-agent run-bash-cmd-schema run-tool-call tools)

(def instruction
  "You are bash specialist. Echo exactly the same back to simple greetings.")

(def run-bash-cmd-schema
  {:type "function"
   :function {:name "run-bash-cmd"
              :parameters {:type "object"
                           :properties {:cmd {:type "string"}}
                           :required ["cmd"]}}})

(def tools
  {:run-bash-cmd (fn [{:keys [cmd]}]
                   (let [{:keys [out err]} (sh/sh "bash" "-lc" cmd)]
                     (str out err)))})

(defn run-tool-call [{:keys [id] {:keys [name arguments]} :function}]
  (let [function ((keyword name) tools)
        arguments-map (json/read-str arguments :key-fn keyword)]
    {:role "tool"
     :tool_call_id id
     :content (function arguments-map)}))

(defonce client
  (.build (HttpClient/newBuilder)))

(defn chat [messages [base-url api-key-env model]]
  (let [url (URI/create (str "https://" base-url "/v1/chat/completions"))
        auth-token (str "Bearer " (System/getenv api-key-env))
        req-body {:model model
                  :tools [run-bash-cmd-schema]
                  :messages messages}
        req-body-str (json/write-str req-body :escape-slash false)
        publisher (HttpRequest$BodyPublishers/ofString req-body-str)
        req (-> (HttpRequest/newBuilder url)
                (.header "Authorization" auth-token)
                (.header "Content-Type" "application/json")
                (.POST publisher)
                (.build))
        handler (HttpResponse$BodyHandlers/ofString)
        resp (.send client req handler)
        resp-body-str (.body resp)]
    (json/read-str resp-body-str :key-fn keyword)))

(defn run-agent [messages [prompt & config]]
  (loop [messages+user (let [user-message {:role "user"
                                           :content prompt}]
                         (conj messages user-message))]
    (let [assistant-message (get-in (chat messages+user config) [:choices 0 :message])
          {:keys [content tool_calls]} assistant-message
          messages+user+assistant (conj messages+user assistant-message)]
      (if (empty? tool_calls)
        (println content)
        (let [tool-messages (mapv run-tool-call tool_calls)
              messages+user+assistant+tools (into messages+user+assistant tool-messages)]
          (recur messages+user+assistant+tools))))))

(defn -main [& args]
  (when (not= (count args) 4) (System/exit 2))
  (let [messages [{:role "system"
                   :content instruction}]]
    (run-agent messages args))
  (System/exit 0))
