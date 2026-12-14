;;; Run `mono`, the nano agent loop on chat completions endpoints. Press ctrl-c to stop.
;;; Usage: clj[clojure] [-J-Dorg.slf4j.simpleLogger.logFile=LOG_FILE] -M[:debug] -m mono BASE_URL API_KEY_ENV MODEL

(ns mono
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpRequest$Builder HttpResponse$BodyHandlers])
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.tools.logging :as log]))

;;; tool call

(def instruction "You are bash specialist.
                  - Echo exactly the same back to simple greetings.
                  - Use `stdin stdout stderr` for simple tasks.
                  - Use only `/tmp` as the workspace.
                  - Never modify anything outside `/tmp`.
                  - Never download, install or `git` clone anything before ask for permission.
                  - Never `sudo` or `rm` anyway.")

(def init-messages #(identity [{:role "system"
                                :content (str/replace % #" +" " ")}]))

(def tools [{:type "function"
             :function {:name "run-bash-cmd"
                        :parameters {:type "object"
                                     :properties {:cmd {:type "string"}}
                                     :required ["cmd"]}}}])

(defmacro defhook [key-kw before-fn after-fn target-fn]
  `(fn [arg-map#]
     (let [updated-map# (update arg-map# ~key-kw ~before-fn)]
       (~after-fn (~target-fn updated-map#)))))

(defmacro defhook [key-kw before-fn after-fn target-fn]
  `(fn [arg-map#]
     (-> arg-map#
         (update ~key-kw ~before-fn)
         (~target-fn)
         (~after-fn))))

(defn before [cmd]
  (println "<<<" cmd)
  (print ">>> [ Enter ] ")
  (flush)
  (while (not (read-line)))
  cmd)

(def after #(doto % ((partial println ">>>"))))

(def run-tools {:run-bash-cmd (let [target (fn [{:keys [cmd]}]
                                             (let [{:keys [out err]} (sh/sh "bash" "-lc"  cmd)]
                                               (str out err)))]
                                (defhook :cmd before after target))})

(defn run-tool-call [{:keys [id]
                      {:keys [name arguments]} :function}]
  (let [function ((keyword name) run-tools)
        arguments-map (json/read-str arguments :key-fn keyword)]
    {:role "tool"
     :tool_call_id id
     :content (function arguments-map)}))

;;; chat complete

(defonce client (.build (HttpClient/newBuilder)))

(defn build-req-body [model messages]
  {:model model
   :tools tools
   :messages messages})

(def debug #(log/spyf :debug "%s" %))

(defn error [resp]
  (let [resp-body-str (.body resp)]
    (when (not= (.statusCode resp) 200)
      (log/errorf "%s" resp-body-str)
      (System/exit 2))
    resp-body-str))

(defn run-chat-complete [[url req-headers-extra model] messages]
  (let [req-body (build-req-body model messages)
        req-body-str (json/write-str req-body :escape-slash false)
        req (-> (reduce-kv HttpRequest$Builder/.header (HttpRequest/newBuilder (URI/create url)) req-headers-extra)
                (.POST (HttpRequest$BodyPublishers/ofString (debug req-body-str)))
                .build)
        resp (.send client req (HttpResponse$BodyHandlers/ofString))
        resp-body-str (error resp)]
    (json/read-str (debug resp-body-str) :key-fn keyword)))

;;; usage complete

(def total-usage-keys [:completes :caches :misses :reasonings :finals :totals])

(def init-total-usage #(zipmap total-usage-keys (repeat 0)))

(defn run-usage-complete [{:keys [prompt_tokens completion_tokens]
                           total :total_tokens
                           {cached :cached_tokens} :prompt_tokens_details
                           {reasoning :reasoning_tokens} :completion_tokens_details}
                          total-usage]
  (let [missed (- prompt_tokens cached)
        final (- completion_tokens reasoning)]
    (merge-with + total-usage (zipmap total-usage-keys [1 cached missed reasoning final total]))))

;;; agent turn loop

(defn info [messages content]
  (when (nil? content)
    (println)
    (log/infof "%s" messages))
  content)

(defn input [messages]
  (print "> ")
  (flush)
  {:role "user"
   :content (->> #(info messages (read-line))
                 repeatedly
                 (drop-while str/blank?)
                 first
                 str/trim)})

(defn output [content messages]
  (if (zero? (:exit (sh/sh "bash" "-lc" "command -v glow")))
    (println "<" (:out (sh/sh "glow" "-" :in content)))
    (println "<" content))
  messages)

(defn report [total-usage]
  (let [{:keys [caches totals]} total-usage]
    (->> totals
         (* 0.01)
         (/ caches)
         (format "%.2f%%")
         (assoc total-usage :hit)
         (println "<<<")))
  total-usage)

(defn run-agent-turn [config [messages total-usage] _]
  (loop [messages (conj messages (input messages))
         total-usage total-usage]
    (let [{:keys [usage]
           [{:keys [message]}] :choices} (run-chat-complete config messages)
          messages (conj messages message)
          {:keys [content tool_calls]} message
          total-usage (report (run-usage-complete usage total-usage))]
      (if (empty? tool_calls)
        (output content [messages total-usage])
        (recur (into messages (mapv run-tool-call tool_calls)) total-usage)))))

;;; agent loop

(defn build-config [[base-url api-key-env model]]
  [(str "https://" base-url "/v1/chat/completions")
   {"Authorization" (str "Bearer " (System/getenv api-key-env))
    "Content-Type" "application/json"}
   model])

(defn run-agent [args]
  (let [config (build-config args)
        messages (init-messages instruction)
        total-usage (init-total-usage)]
    (reduce (partial run-agent-turn config) [messages total-usage] (repeat \_))))

(defn -main [& args]
  (run-agent args))
