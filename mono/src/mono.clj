;;; Mono, the nano agent loop on chat completions endpoints.
;;; Usage: clj [-J-Dorg.slf4j.simpleLogger.logFile=LOG_FILE] -M[:debug] -m mono BASE_URL API_KEY_ENV MODEL

(ns mono
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpRequest$Builder HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.tools.logging :as log]))

(def instruction {:role "system"
                  :content (str/join "\n" ["You are bash specialist"
                                           "- Echo exactly the same back to simple greetings."
                                           "- Use `stdin stdout stderr` for non-complex tasks."
                                           "- Your default workspace is not the `CWD` but `/tmp`."
                                           "- Neither download nor install anything before consult with me for permission."
                                           "- Never `sudo` and never `rm` anyway."])})

(def tools [{:type "function"
             :function {:name "run-bash-cmd"
                        :parameters {:type "object"
                                     :properties {:cmd {:type "string"}}
                                     :required ["cmd"]}}}])

(defn before [cmd]
  (println "<<<" cmd)
  (print ">>> [ Enter ] ")
  (flush)
  (read-line)
  cmd)

(defn after [res] (doto res ((partial println ">>>"))))

(def run-tools {:run-bash-cmd (fn [{:keys [cmd]}]
                                (let [{:keys [out err]} (sh/sh "bash" "-lc" (before cmd))]
                                  (after (str out err))))})

(defn run-tool-call [{:keys [id]
                      {:keys [name arguments]} :function}]
  (let [function ((keyword name) run-tools)
        arguments-map (json/read-str arguments :key-fn keyword)]
    {:role "tool"
     :tool_call_id id
     :content (function arguments-map)}))

(defn build-req-body [model messages]
  {:model model
   :tools tools
   :messages messages})

(def debug #(log/spyf :debug "%s" %))

(defonce client (.build (HttpClient/newBuilder)))

(defn run-chat-complete [[url req-headers-extra model] messages]
  (let [req-body (build-req-body model messages)
        req-body-str (json/write-str req-body :escape-slash false)
        req (-> url
                URI/create
                HttpRequest/newBuilder
                (as-> builder
                      (reduce-kv HttpRequest$Builder/.header builder req-headers-extra)
                      (->> (debug req-body-str)
                            HttpRequest$BodyPublishers/ofString
                            (.POST builder)
                            (.build))))
        resp (.send client req (HttpResponse$BodyHandlers/ofString))
        resp-body-str (.body resp)]
    (json/read-str (debug resp-body-str) :key-fn keyword)))

(defn input []
  (print "> ")
  (flush)
  {:role "user"
   :content (read-line)})

(defn output [content messages]
  (if (->> "command -v glow"
           (sh/sh "bash" "-lc")
           :exit
           zero?)
    (->> content
         (sh/sh "glow" "-" :in)
         :out
         (println "<"))
    (println "<" content))
  messages)

(defn run-agent-turn [config messages _]
  (loop [messages (conj messages (input))]
    (let [{[{:keys [message]}] :choices} (run-chat-complete config messages)
          messages (conj messages message)
          {:keys [content tool_calls]} message]
      (if (empty? tool_calls)
        (output content messages)
        (recur (into messages (mapv run-tool-call tool_calls)))))))

(defn run-agent [config]
  (reduce (partial run-agent-turn config) [instruction] (repeat \_)))

(defn build-config [[base-url api-key-env model]]
  [(str "https://" base-url "/v1/chat/completions")
   {"Authorization" (str "Bearer " (System/getenv api-key-env))
    "Content-Type" "application/json"}
   model])

(defn -main [& args]
  (run-agent (build-config args)))
