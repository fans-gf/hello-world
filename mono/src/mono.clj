;;; Mono, the nano agent loop on chat completions endpoints.
;;; Usage: clj -M -m mono BASE_URL API_KEY_ENV MODEL MAX_TOOL_CALLS[inf<0|off=0|norm>0]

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

(defn run-max-tool-calls [{:keys [max-tool-calls]} i]
  (when (and (nat-int? max-tool-calls) (= i max-tool-calls))
    (System/exit 2)))

(defonce client (.build (HttpClient/newBuilder)))

(defn run-chat-complete [{:keys [base-url api-key-env model]} messages]
  (let [uri (URI/create (str "https://" base-url "/v1/chat/completions"))
        auth-token (str "Bearer " (System/getenv api-key-env))
        req-body {:model model
                  :tools [run-bash-cmd-schema]
                  :messages messages}
        req-body-str (json/write-str req-body :escape-slash false)
        publisher (HttpRequest$BodyPublishers/ofString req-body-str)
        req (-> (HttpRequest/newBuilder uri)
                (.header "Authorization" auth-token)
                (.header "Content-Type" "application/json")
                (.POST publisher)
                (.build))
        handler (HttpResponse$BodyHandlers/ofString)
        resp (.send client req handler)
        resp-body-str (.body resp)]
    (json/read-str resp-body-str :key-fn keyword)))

(defn input []
  (print "> ")
  (flush)
  (read-line))

(defn output [content messages]
  (printf "< %s\n" content)
  messages)

(defn run-agent-turn [config messages _]
  (loop [messages (conj messages {:role "user" :content (input)})
         i 0]
    (let [{[{:keys [message]}] :choices} (run-chat-complete config messages)
          messages (conj messages message)
          {:keys [content tool_calls]} message]
      (if (empty? tool_calls)
        (output content messages)
        (do (run-max-tool-calls config i)
            (recur (into messages (mapv run-tool-call tool_calls))
                   (inc i)))))))

(defn parse-config [[base-url api-key-env model max-tool-calls]]
  {:base-url base-url
   :api-key-env api-key-env
   :model model
   :max-tool-calls (Long/parseLong max-tool-calls)})

(defn -main [& args]
  (let [config (parse-config args)]
    (reduce (partial run-agent-turn config)
            [{:role "system" :content "Your are bash specialist."}]
            (repeat \_))))
