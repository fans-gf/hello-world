;;; Run "noob", the nano agent loop on chat completion endpoints.
;;; 
;;; Usage: clj -M -m noob [options]
;;; 
;;; Options:
;;;   -b, --base-url BASE_URL                            [ required ]
;;;   -e, --api-key-env API_KEY_ENV                      [ required ]
;;;   -m, --model MODEL                                  [ required ]
;;;   -r, --reasoning-effort REASONING_EFFORT  max
;;;   -a, --user-agent USER_AGENT              clj-http
;;;   -U, --show-usage
;;;   -C, --confirm-tool-call                            [ Press Enter to confirm. ]
;;;   -s, --prompt-symbol PROMPT_SYMBOL        ascii     [ ascii | icon | emoji ]
;;;   -h, --help
;;;
;;; [ Press ctrl-d to save. ]
;;; [ Press ctrl-c to stop. ]

(ns noob
  (:require [camel-snake-kebab.core :as csk]
            [cheshire.core :as json]
            [clj-http.client :as http]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.tools.cli :as cli]
            [tick.core :as t]))

(declare cli-options input-save instruction ->kebab-kw options !parse-options!
         prompt-strings ps-assistant ps-confirm ps-result ps-tool ps-usage ps-user
         run-agent-turn run-bash-cmd-schema run-chat-complete run-tool-call run-usage-complete
         !save ->snake-str tools total-usage-keys)

(def cli-options
  [["-b" "--base-url BASE_URL" "[ required ]" :missing "Missing: --base-url"]
   ["-e" "--api-key-env API_KEY_ENV" "[ required ]" :missing "Missing: --api-key-env"]
   ["-m" "--model MODEL" "[ required ]" :missing "Missing: --model"]
   ["-r" "--reasoning-effort REASONING_EFFORT" :default "max"]
   ["-a" "--user-agent USER_AGENT" :default "clj-http"]
   ["-U" "--show-usage"]
   ["-C" "--confirm-tool-call" "[ Press Enter to confirm. ]"]
   ["-s" "--prompt-symbol PROMPT_SYMBOL" "[ ascii | icon | emoji ]" :default "ascii"]
   ["-h" "--help"]])

(def prompt-strings
  (let [symbol-keys [:ascii :icon :emoji]
        role-keys    [:ps-user :ps-assistant :ps-tool :ps-result :ps-usage :ps-confirm]
        role-values [["> "     "<"           "<<<"    ">>>"      "<<"      ">>> [ Enter ] "]
                     ["❯ "     "✦ <"         "⚙ <<<"  "↳ >>>"    "∑ <<"    "⚠ >>> [ ⏎ ] "]
                     ["👤 > "  "🤖 <"        "🛠️ <<<" "📥 >>>"   "📊 <<"   "⚠️ >>> [ ↩️ ] "]]]
    (zipmap symbol-keys
            (map (partial zipmap role-keys)
                 role-values))))

(defn !parse-options! [args]
  (let [{:keys [summary options errors]} (cli/parse-opts args cli-options)
        help (str "Run noob, the nano agent loop on chat completion endpoints.\n\n"
                  "Usage: clj -M -m noob [options]\n\nOptions:\n"
                  summary)]
    (when (:help options)
      (println help)
      (System/exit 0))
    (when errors
      (binding [*out* *err*]
        (println (str/join "\n" errors))
        (println)
        (println help)
        (System/exit 2)))
    (let [{:keys [ps-user ps-assistant ps-tool ps-result ps-usage ps-confirm]}
          ((-> options :prompt-symbol keyword) prompt-strings)]
      (def ps-user ps-user)
      (def ps-assistant ps-assistant)
      (def ps-tool ps-tool)
      (def ps-result ps-result)
      (def ps-usage ps-usage)
      (def ps-confirm ps-confirm))
    (def options options)))

(defn input-save [prompt-string messages]
  (loop [saved? false]
    (print prompt-string)
    (flush)
    (or (read-line)
        (do (if saved?
              (println "[ No new messages to save. ]")
              (!save messages))
            (recur true)))))

(defn !save [messages]
  (let [now (t/date-time)
        fmt (t/formatter "yyyyMMdd_HHmmss")
        now-str (t/format fmt now)
        file-name (str "messages_" now-str ".txt")
        messages-str (json/generate-string messages {:key-fn ->snake-str})]
    (spit file-name messages-str)
    (println)
    (println "[" file-name "saved. ]")))

(def instruction
  (str/join "\n"
            ["You are bash specialist."
             "- Echo exactly the same back to simple greetings."
             "- Prefer to use `stdin stdout stderr` for non-complex tasks."
             "- Always use `/tmp` as default work space rather than the current directory."
             "- Don't download or install anything before consult with me for permission."
             "- Forbidden from `sudo`-ing anyway."
             "- Forbidden from `rm`-ing anything anyway."]))

(def run-bash-cmd-schema
  {:type "function"
   :function {:name "run-bash-cmd"
              :parameters {:type "object"
                           :properties {:cmd {:type "string"}}
                           :required ["cmd"]}}})

(def total-usage-keys
  [:completes :caches :misses :reasonings :finals])

(def ->kebab-kw
  (memoize csk/->kebab-case-keyword))

(def ->snake-str
  (memoize csk/->snake_case_string))

(def tools
  {:run-bash-cmd (fn [{:keys [cmd]} {:keys [before! after!]}]
                   (when before! (before! cmd))
                   (let [{:keys [exit out err]} (sh/sh "bash" "-lc" cmd)
                         result (if (zero? exit)
                                  (str out err)
                                  (str "exit_code=" exit "\n" out err))]
                     (when after! (doto result after!))))})

(defn run-tool-call [{:keys [id]
                      {:keys [name arguments]} :function}
                     messages]
  (let [function ((keyword name) tools)
        arguments-map (json/parse-string arguments ->kebab-kw)
        {:keys [confirm-tool-call]} options
        hook {:before! (fn [cmd]
                         (when confirm-tool-call
                           (println ps-tool)
                           (println cmd)
                           (input-save ps-confirm messages)))
              :after! (fn [result]
                        (when confirm-tool-call
                          (println ps-result)
                          (println result)))}]
    {:role "tool"
     :tool-call-id id
     :content (function arguments-map hook)}))

(defn run-chat-complete [messages]
  (let [{:keys [base-url api-key-env model reasoning-effort user-agent]} options
        url (str "https://" base-url "/v1/chat/completions")
        api-key (System/getenv api-key-env)
        auth-token (str "Bearer " api-key)]
    (let [resp (http/post url
                          {:headers {:authorization auth-token
                                     :user-agent user-agent}
                           :cookie-policy :none
                           :content-type :json
                           :json-opts {:key-fn ->snake-str}
                           :accept :json
                           :decompress-body false
                           :form-params {:model model
                                         :reasoning-effort reasoning-effort
                                         :tools [run-bash-cmd-schema]
                                         :messages messages}})]
      (-> resp :body (json/parse-string ->kebab-kw)))))

(defn run-usage-complete [{:keys [prompt-tokens completion-tokens]
                           {cached :cached-tokens} :prompt-tokens-details
                           {reasoning :reasoning-tokens} :completion-tokens-details}
                          total-usage]
  (let [missed (- prompt-tokens cached)
        final (- completion-tokens reasoning)
        total-usage-complete (merge-with + total-usage
                                         (zipmap total-usage-keys
                                                 [1  cached missed reasoning final]))
        {:keys [completes caches misses reasonings finals]} total-usage-complete
        total (+ caches misses reasonings finals)]
    (when (:show-usage options)
      (println ps-usage)
      (printf "No. %,-12d%16s%16s%16s%16s%16s\n"
              completes "cached" "missed" "reasoning" "final" "total")
      (printf "%-16s%,16d%,16d%,16d%,16d%15.2f%%\n"
              "complete" cached missed reasoning final (/ (* 100.0 caches) total))
      (printf "%-16s%,16d%,16d%,16d%,16d%,16d\n"
              "session" caches misses reasonings finals total))
    total-usage-complete))

(defn run-agent-turn [[messages total-usage]]
  (loop [messages+user (let [prompt (input-save ps-user messages)
                             user-message {:role "user"
                                           :content prompt}]
                         (conj messages user-message))
         total-usage total-usage]
    (let [{:keys [usage]
           [{assistant-message :message}] :choices} (run-chat-complete messages+user)
          {:keys [tool-calls content]} assistant-message
          messages+user+assistant (conj messages+user assistant-message)
          total-usage-complete (run-usage-complete usage total-usage)]
      (if (empty? tool-calls)
        (do (println ps-assistant)
            (println content)
            [messages+user+assistant total-usage])
        (let [n (count tool-calls)
              messages+user+assistant+tools (loop [i 0
                                                   messages+user+assistant messages+user+assistant]
                                              (if (= i n)
                                                messages+user+assistant
                                                (let [tool-call (tool-calls i)
                                                      tool-message (run-tool-call tool-call messages+user+assistant)
                                                      messages+user+assistant+tool (conj messages+user+assistant tool-message)]
                                                  (recur (inc i) messages+user+assistant+tool))))]
          (recur messages+user+assistant+tools total-usage-complete))))))

(defn -main [& args]
  ((!parse-options! args)
   (println "[ Press ctrl-d to save. ]")
   (println "[ Press ctrl-c to stop. ]")
   (let [messages [{:role "system"
                    :content instruction}]
         total-usage (zipmap total-usage-keys
                             (repeat 0))]
     (loop [session [messages total-usage]]
       (recur (run-agent-turn session))))))
