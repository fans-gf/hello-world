;;; Run "nono", the single turn agent loop on chat completions endpoints.
;;; 
;;; Usage: clj -M -m nono PROMPT BASE_URL API_KEY_ENV MODEL

(ns nono
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]))

(def instruction "You are bash specialist. Echo exactly the same back to simple greetings.")

(def run-bash-cmd-schema {:type "function"
                          :function {:name "run-bash-cmd"
                                     :parameters {:type "object"
                                                  :properties {:cmd {:type "string"}}
                                                  :required ["cmd"]}}})

(def tools {:run-bash-cmd (fn [{:keys [cmd]}]
                            (let [{:keys [out err]} (sh/sh "bash" "-lc" cmd)]
                              (str out err)))})

(defn run-tool-call [{:keys [id] {:keys [name arguments]} :function}]
  (let [arguments (json/read-str arguments :key-fn keyword)]
    {:role "tool"
     :tool_call_id id
     :content (((keyword name) tools) arguments)}))

(defonce client (.build (HttpClient/newBuilder)))

(defn chat [messages [base-url api-key-env model]]
  (let [url (URI/create (str "https://" base-url "/v1/chat/completions"))
        auth-token (str "Bearer " (System/getenv api-key-env))
        req-body-str (json/write-str {:model model
                                      :tools [run-bash-cmd-schema]
                                      :messages messages}
                                     :escape-slash false)
        req (-> (HttpRequest/newBuilder url)
                (.header "Authorization" auth-token)
                (.header "Content-Type" "application/json")
                (.POST (HttpRequest$BodyPublishers/ofString req-body-str))
                (.build))
        resp-body-str (.body (.send client req (HttpResponse$BodyHandlers/ofString)))]
    (json/read-str resp-body-str :key-fn keyword)))

(defn -main [& args]
  (when (< (count args) 4) (System/exit 2))
  (let [[prompt & args] args]
    (loop [messages [{:role "system" :content instruction}
                     {:role "user" :content prompt}]]
      (let [message (get-in (chat messages args)  [:choices 0 :message])
            {:keys [content tool_calls]} message]
        (if (-> tool_calls seq not)
          (println content)
          (recur (into (conj messages message) (mapv run-tool-call tool_calls)))))))
  (System/exit 0))
