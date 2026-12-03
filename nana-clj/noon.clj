;;; Run "noon", the nano agent loop on chat completions endpoints.
;;; 
;;; Usage: clj -M -m noon BASE_URL API_KEY_ENV MODEL REASONING_EFFORT

(ns noon
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [clojure.string :as str]))

(declare args client ->dop input instruction run-agent-turn run-bash-cmd-schema run-chat-complete run-tool-call tools ->top)

(defn ->top [arg ret]
  (doto (str/trim ret) ((partial println arg))))

(defn ->dop [arg ret]
  (do (->> arg str/trim (println "<")) ret))

(defn input [arg]
  (print arg "")
  (flush)
  (->> (repeatedly #(some-> (read-line) str/trim))
       (drop-while empty?)
       first))

(def instruction
  (str/join "\n"
            ["You are bash specialist."
             "- Echo exactly the same back to simple greetings."
             "- Use `stdin stdout stderr` for non-complex tasks."
             "- Your default workspace is not the `CWD` but `/tmp`."
             "- Neither download nor install anything before consult with me for permission."
             "- Neither `sudo` nor `rm` anyway."]))

(def run-bash-cmd-schema
  {:type "function"
   :function {:name "run-bash-cmd"
              :parameters {:type "object"
                           :properties {:cmd {:type "string"}}
                           :required ["cmd"]}}})

(def tools
  {:run-bash-cmd (fn [{:keys [cmd]}]
                   (let [{:keys [out err]} (sh/sh "bash" "-lc" (->top ">>>" cmd))]
                     (->top "<<<" (str out err))))})

(defn run-tool-call [{:keys [id] {:keys [name arguments]} :function}]
  (let [function ((keyword name) tools)
        arguments-map (json/read-str arguments :key-fn keyword)]
    {:role "tool"
     :tool_call_id id
     :content (function arguments-map)}))

(defonce client
  (.build (HttpClient/newBuilder)))

(defn run-chat-complete [messages [base-url api-key-env model reasoning-effort]]
  (let [uri (URI/create (str "https://" base-url "/v1/chat/completions"))
        auth-token (str "Bearer " (System/getenv api-key-env))
        req-body {:model model
                  :reasoning_effort reasoning-effort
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

(defn run-agent-turn [messages _]
  (loop [messages (conj messages {:role "user" :content (input ">")})]
    (let [{[{:keys [message]}] :choices} (run-chat-complete messages args)
          {:keys [content tool_calls]} message
          messages (conj messages message)]
      (if (empty? tool_calls)
        (->dop content messages)
        (recur (into messages (mapv run-tool-call tool_calls)))))))

(defn -main [& args]
  (when (not= (count args) 4) (System/exit 2))
  (def args args)
  (println "[ Press ctrl-c to stop. ]")
  (reduce run-agent-turn [{:role "system" :content instruction}] (repeat \_)))
