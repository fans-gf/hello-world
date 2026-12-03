;;; Run noon, the nano agent loop on chat completion endpoints.
;;; 
;;; Usage: clj [-J-Dorg.slf4j.simpleLogger.logFile=LOG_FILE] -M:[off|noon] -m noon [options]
;;; 
;;; Options:
;;;   -a, --user-agent USER_AGENT
;;;   -b, --base-url BASE_URL                        [ required ]
;;;   -e, --api-key-env API_KEY_ENV                  [ required ]
;;;   -m, --model MODEL                              [ required ]
;;;   -t, --max-tokens MAX_TOKENS              2048
;;;   -r, --reasoning-effort REASONING_EFFORT  max
;;;   -h, --help

(ns noon
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.tools.cli :as cli]
            [clojure.tools.logging :as log]))

(declare client cli-options ->debug ->dop input instruction options parse-options!
         run-agent-turn run-bash-cmd-schema run-chat-complete run-tool-call run-usage-complete
         tools ->top total-usage-keys ->trim)

;;; util

(defn ->trim [ret] (cond-> ret (string? ret) str/trim))
(defn ->top [ps ret] (doto (->trim ret) ((partial println ps))))
(defn ->dop [ps item ret] (do (->> item ->trim (println ps)) ret))
(defn ->debug [fmt ret] (->> ret ->trim (log/spyf :debug fmt)))

(defn input [ps]
  (print ps "")
  (flush)
  (->> (repeatedly #(some-> (read-line) str/trim))
       (drop-while empty?)
       first))

;;; conf

(def cli-options [["-a" "--user-agent USER_AGENT" :default ""]
                  ["-b" "--base-url BASE_URL" "[ required ]" :missing "Missing: --base-url"]
                  ["-e" "--api-key-env API_KEY_ENV" "[ required ]" :missing "Missing: --api-key-env"]
                  ["-m" "--model MODEL" "[ required ]" :missing "Missing: --model"]
                  ["-t" "--max-tokens MAX_TOKENS" :default 2048 :parse-fn parse-long]
                  ["-r" "--reasoning-effort REASONING_EFFORT" :default "max"]
                  ["-h" "--help"]])

(defn parse-options! [args]
  (let [{:keys [summary options errors]} (cli/parse-opts args cli-options)
        help (str/join "\n" ["Run noon, the nano agent loop on chat completion endpoints.\n"
                             "Usage: clj [-J-Dorg.slf4j.simpleLogger.logFile=LOG_FILE] -M:[off|noon] -m noon [options]\n"
                             "Options:"
                             summary])]
    (when (:help options)
      (println help)
      (System/exit 0))
    (when errors
      (binding [*out* *err*]
        (println (str/join "\n" errors))
        (println)
        (println help)
        (System/exit 2)))
    (def options options)))

(defonce client (.build (HttpClient/newBuilder)))

;;; agent

(def instruction (str/join "\n" ["You are bash specialist."
                                 "- Echo exactly the same back to simple greetings."
                                 "- Use `stdin stdout stderr` for non-complex tasks."
                                 "- Your default workspace is not the `CWD` but `/tmp`."
                                 "- Neither download nor install anything before consult with me for permission."
                                 "- Never `sudo` and never `rm` anyway."]))

(def run-bash-cmd-schema {:type "function"
                          :function {:name "run-bash-cmd"
                                     :parameters {:type "object"
                                                  :properties {:cmd {:type "string"}}
                                                  :required ["cmd"]}}})

(def tools {:run-bash-cmd (fn [{:keys [cmd]}]
                            (let [{:keys [out err]} (sh/sh "bash" "-lc" (->top ">>>" cmd))]
                              (->top "<<<" (str out err))))})

(defn run-tool-call [{:keys [id]
                      {:keys [name arguments]} :function}]
  (let [function ((keyword name) tools)
        arguments-map (json/read-str arguments :key-fn keyword)]
    {:role "tool"
     :tool_call_id id
     :content (function arguments-map)}))

(defn run-chat-complete [{:keys [user-agent base-url api-key-env model max-tokens reasoning-effort]}
                         messages]
  (let [uri (URI/create (str "https://" base-url "/v1/chat/completions"))
        auth-token (str "Bearer " (System/getenv api-key-env))
        req-body {:model model
                  :max_tokens max-tokens
                  :reasoning_effort reasoning-effort
                  :tools [run-bash-cmd-schema]
                  :messages messages}
        req-body-str (json/write-str req-body :escape-slash false)
        publisher (HttpRequest$BodyPublishers/ofString (->debug ">>> %s" req-body-str))
        req (-> (HttpRequest/newBuilder uri)
                (.header "Authorization" auth-token)
                (.header "Content-Type" "application/json")
                (.header "User-Agent" user-agent)
                (.POST publisher)
                (.build))
        handler (HttpResponse$BodyHandlers/ofString)
        resp (.send client req handler)
        resp-body-str (.body resp)]
    (json/read-str (->debug "<<< %s" resp-body-str) :key-fn keyword)))

(def total-usage-keys [:completes :caches :misses :reasonings :finals])

(defn run-usage-complete [{:keys [prompt_tokens completion_tokens]
                           {cached :cached_tokens} :prompt_tokens_details
                           {reasoning :reasoning_tokens} :completion_tokens_details}
                          total-usage]
  (let [missed (- prompt_tokens cached)
        final (- completion_tokens reasoning)]
    (merge-with + total-usage (zipmap total-usage-keys [1 cached missed reasoning final]))))

(defn run-agent-turn [[messages total-usage] _]
  (loop [messages (conj messages {:role "user" :content (input \>)})
         total-usage total-usage]
    (let [{:keys [usage]
           [{:keys [message]}] :choices} (run-chat-complete options messages)
          messages (conj messages message)
          {:keys [content tool_calls]} message
          total-usage (->top "<<<" (run-usage-complete usage total-usage))]
      (if (empty? tool_calls)
        (->dop \< content [messages total-usage])
        (recur (into messages (mapv run-tool-call tool_calls)) total-usage)))))

;;; main

(defn -main [& args]
  (parse-options! args)
  (println "[ Press ctrl-c to stop. ]")
  (let [messages [{:role "system" :content instruction}]
        total-usage (zipmap total-usage-keys (repeat 0))]
    (reduce run-agent-turn [messages total-usage] (repeat \_))))
