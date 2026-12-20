#!/usr/bin/env bb

;;; Usage: [bb] mono.bb URL API_KEY MODEL ;;;

(require '[babashka.http-client :as http] '[babashka.process :as p] '[cheshire.core :as json])

;;; tool call ;;;

(def run-bash-cmd-tool {:type "function"
                        :function {:name "run-bash-cmd"
                                   :parameters {:type "object" :properties {:cmd {:type "string"}} :required ["cmd"]}}})

(def run-tools {:run-bash-cmd (fn [{:keys [cmd]}]
                                (let [{:keys [out err]} (p/sh ["bash" "-lc" cmd] {:continue true})]
                                  (str out err)))})

(defn run-tool-call [{:keys [id] {:keys [name arguments]} :function}]
  (let [function ((keyword name) run-tools) arguments (json/parse-string arguments true)]
    {:role "tool" :tool_call_id id :content (function arguments)}))

;;; chat complete ;;;

(defn run-chat-complete [[url req-headers-extra model] messages]
  (let [req-body {:model model :tools [run-bash-cmd-tool] :messages messages}
        req-body-str (json/generate-string req-body)
        resp (http/post url {:headers req-headers-extra :body req-body-str})
        resp-body-str (:body resp)]
    (json/parse-string resp-body-str true)))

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

(def -main #(reduce (partial run-agent-turn (build-config %)) [] (repeat \_)))

(-main *command-line-args*)
