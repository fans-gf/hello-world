;; Usage: clj -M[:debug]:test

(ns mono.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [mono.core]))

(def lt3 (apply str (repeat 3 \<)))
(def gt3 (apply str (repeat 3 \>)))

(def test-config
  [(str "https://" "example.com" "/v1/chat/completions")
   {"Authorization" "Bearer secret" "Content-Type" "application/json"}
   "gpt-test"])

(def sample-usage
  {:prompt_tokens 100
   :completion_tokens 40
   :total_tokens 140
   :prompt_tokens_details {:cached_tokens 30}
   :completion_tokens_details {:reasoning_tokens 15}})

(defn mock-resp [status body]
  (reify java.net.http.HttpResponse
    (statusCode [_] status)
    (body [_] body)))

(defn tool-msg
  ([id cmd] (tool-msg id cmd sample-usage))
  ([id cmd usage]
   {:usage usage
    :choices [{:message {:role "assistant"
                         :tool_calls [{:id id
                                       :function {:name "run-bash-cmd"
                                                  :arguments (json/write-str {:cmd cmd})}}]}}]}))

(defn text-msg
  ([content] (text-msg content sample-usage))
  ([content usage]
   {:usage usage
    :choices [{:message {:role "assistant" :content content}}]}))

(deftest tools-and-hooks-test
  (testing "tool schema, defhook macro, before/after/report hooks, and bash runner"
    (is (= [mono.core/run-bash-cmd-tool] mono.core/tools))
    (is (= ["run-bash-cmd" ["cmd"]]
           [(get-in mono.core/run-bash-cmd-tool [:function :name])
            (get-in mono.core/run-bash-cmd-tool [:function :parameters :required])]))

    (let [events (atom [])
          hooked (mono.core/defhook :cmd
                   (fn [v] (swap! events conj [:before v]) (str v " --safe"))
                   (fn [res] (swap! events conj [:after res]) (str "[" res "]"))
                   (fn [{:keys [cmd]}] (swap! events conj [:origin cmd]) (str "ran:" cmd)))]
      (is (= "[ran:ls --safe]" (hooked {:cmd "ls"})))
      (is (= [[:before "ls"]
              [:origin "ls --safe"]
              [:after "ran:ls --safe"]]
             @events)))

    (is (nil? (with-in-str "\n" (mono.core/read-linefeed))))

    (let [res (atom nil)]
      (is (= [(str lt3 " ls\n" gt3 " [ Enter ] ") "ls"]
             [(with-out-str (with-in-str "\n" (reset! res (mono.core/before "ls"))))
              @res])))

    (let [res (atom nil)]
      (is (= [(str gt3 " ok\n") "ok"]
             [(with-out-str (reset! res (mono.core/after "ok")))
              @res])))

    (let [res (atom nil)
          u {:completes 1 :caches 30 :misses 70 :reasonings 15 :finals 25 :totals 140}]
      (is (= [(with-out-str (println lt3 (assoc u :hit "21.43%"))) u]
             [(with-out-str (reset! res (mono.core/report u)))
              @res])))

    (with-redefs [sh/sh (fn [& args]
                          (is (= ["bash" "-lc" "pwd"] args))
                          {:out "/tmp\n" :err ""})]
      (is (= "/tmp\n" (mono.core/run-bash-cmd {:cmd "pwd"}))))

    (let [res (atom nil)]
      (with-redefs [sh/sh (fn [& args]
                            (is (= ["bash" "-lc" "echo hi"] args))
                            {:out "out\n" :err "err"})]
        (is (= [(str lt3 " echo hi\n" gt3 " [ Enter ] " gt3 " out\nerr\n")
                "out\nerr"]
               [(with-out-str (with-in-str "\n" (reset! res ((:run-bash-cmd mono.core/run-tools) {:cmd "echo hi"}))))
                @res]))))

    (with-redefs [mono.core/run-tools {:run-bash-cmd #(str "ran:" (:cmd %))}]
      (is (= {:role "tool" :tool_call_id "c1" :content "ran:ls"}
             (mono.core/run-tool-call {:id "c1" :function {:name "run-bash-cmd" :arguments "{\"cmd\":\"ls\"}"}})))))

  (testing "build-req-body, debug, error, usage accumulation, init helpers, and build-config"
    (let [msgs [{:role "user" :content "Hi"}]]
      (is (= {:model "gpt-test" :tools mono.core/tools :messages msgs}
             (mono.core/build-req-body "gpt-test" msgs))))

    (is (= "payload" (mono.core/debug "payload")))
    (is (= "ok" (mono.core/error (mock-resp 200 "ok"))))
    (let [{:keys [exit err]}
          (sh/sh "clj" "-M" "-e"
                 "(require 'mono.core) (mono.core/error (reify java.net.http.HttpResponse (statusCode [_] 429) (body [_] \"rate-limit-err\")))")]
      (is (= 2 exit))
      (is (str/includes? err "rate-limit-err")))

    (is (= {:completes 0 :caches 0 :misses 0 :reasonings 0 :finals 0 :totals 0}
           (mono.core/init-total-usage 0)))
    (is (= {:completes 5 :caches 5 :misses 5 :reasonings 5 :finals 5 :totals 5}
           (mono.core/init-total-usage 5)))

    (let [u1 (mono.core/run-usage-complete sample-usage (mono.core/init-total-usage 0))
          u2 (mono.core/run-usage-complete sample-usage u1)]
      (is (= {:completes 1 :caches 30 :misses 70 :reasonings 15 :finals 25 :totals 140} u1))
      (is (= {:completes 2 :caches 60 :misses 140 :reasonings 30 :finals 50 :totals 280} u2)))

    (is (= [{:role "system" :content "a b\n c"}]
           (mono.core/init-messages "a   b\n   c")))
    (is (not (str/includes? (:content (first (mono.core/init-messages mono.core/instruction))) "  ")))

    (let [[url headers model] (mono.core/build-config ["example.com" "PATH" "gpt-test"])]
      (is (= (first test-config) url))
      (is (= "application/json" (headers "Content-Type")))
      (is (some? (re-find #"^Bearer " (headers "Authorization"))))
      (is (= "gpt-test" model)))))

(deftest http-and-io-test
  (testing "run-chat-complete sends POST, extracts body via error, spies with debug, and parses JSON"
    (let [req* (atom nil)
          debug-items (atom [])
          checked-resp (atom nil)
          resp-json (json/write-str (text-msg "Done"))
          resp-obj (mock-resp 200 resp-json)
          client (proxy [java.net.http.HttpClient] []
                   (send [req _]
                     (reset! req* req)
                     resp-obj))]
      (with-redefs [mono.core/client client
                    mono.core/error (fn [resp]
                                      (reset! checked-resp resp)
                                      (.body resp))
                    mono.core/debug (fn [item]
                                      (swap! debug-items conj item)
                                      item)]
        (is (= "Done" (get-in (mono.core/run-chat-complete test-config [{:role "user" :content "Hi"}])
                              [:choices 0 :message :content])))
        (is (= resp-obj @checked-resp))
        (is (= 2 (count @debug-items)))
        (is (= {:model "gpt-test" :tools mono.core/tools :messages [{:role "user" :content "Hi"}]}
               (json/read-str (first @debug-items) :key-fn keyword)))
        (is (= resp-json (second @debug-items)))
        (is (= (first test-config) (str (.uri ^java.net.http.HttpRequest @req*))))
        (is (= "POST" (.method ^java.net.http.HttpRequest @req*)))
        (is (= ["Bearer secret"] (.allValues (.headers ^java.net.http.HttpRequest @req*) "Authorization")))
        (is (= ["application/json"] (.allValues (.headers ^java.net.http.HttpRequest @req*) "Content-Type")))))

    (let [err-resp (mock-resp 429 "{\"error\":\"rate limit\"}")
          err-client (proxy [java.net.http.HttpClient] []
                       (send [_ _] err-resp))]
      (with-redefs [mono.core/client err-client
                    mono.core/debug identity
                    mono.core/error (fn [resp]
                                      (if (= (.statusCode resp) 200)
                                        (.body resp)
                                        (throw (ex-info "exit-2" {:status (.statusCode resp)
                                                                  :body (.body resp)}))))]
        (is (= {:status 429 :body "{\"error\":\"rate limit\"}"}
               (try
                 (mono.core/run-chat-complete test-config [{:role "user" :content "Hi"}])
                 nil
                 (catch clojure.lang.ExceptionInfo e
                   (ex-data e))))))))

  (testing "info, read-content, input, glow, and output"
    (let [res (atom nil)]
      (is (= ["" "hello"]
             [(with-out-str (reset! res (mono.core/info [{:role "system" :content "sys"}] "hello")))
              @res]))
      (is (= ["\n" nil]
             [(with-out-str (reset! res (mono.core/info [{:role "system" :content "sys"}] nil)))
              @res])))

    (let [seen (atom [])
          msgs [{:role "system" :content "sys"}]]
      (with-redefs [mono.core/info (fn [m c]
                                     (swap! seen conj [m c])
                                     c)]
        (is (= "cmd" (with-in-str "\n   \n  cmd  \n" (mono.core/read-content msgs))))
        (is (= [[msgs ""] [msgs "   "] [msgs "  cmd  "]] @seen))))

    (let [msgs [{:role "system" :content "sys"}]
          res (atom nil)]
      (with-redefs [mono.core/read-content (fn [m]
                                             (is (= msgs m))
                                             "trimmed-cmd")]
        (is (= ["> " {:role "user" :content "trimmed-cmd"}]
               [(with-out-str (reset! res (mono.core/input msgs)))
                @res]))))

    (with-redefs [sh/sh (fn [& args]
                          (if (= ["bash" "-lc" "command -v glow"] args)
                            {:exit 0}
                            (do (is (= ["glow" "-" :in "hi"] args))
                                {:out "rendered-hi"})))]
      (let [res (atom nil)]
        (is (= ["< rendered-hi\n" true]
               [(with-out-str (reset! res (mono.core/glow "hi")))
                @res])))
      (let [res (atom nil)]
        (is (= ["< rendered-hi\n" [{:role "assistant" :content "hi"}]]
               [(with-out-str (reset! res (mono.core/output "hi" [{:role "assistant" :content "hi"}])))
                @res]))))

    (with-redefs [sh/sh (fn [& _] {:exit 1})]
      (let [res (atom nil)]
        (is (= ["" nil]
               [(with-out-str (reset! res (mono.core/glow "hi")))
                @res])))
      (let [res (atom nil)]
        (is (= ["< hi\n" [{:role "assistant" :content "hi"}]]
               [(with-out-str (reset! res (mono.core/output "hi" [{:role "assistant" :content "hi"}])))
                @res]))))))
(deftest agent-loop-and-main-test
  (testing "single turn without tool calls updates messages and total-usage"
    (with-redefs [sh/sh (constantly {:exit 1})
                  mono.core/input (fn [msgs]
                                    (is (= [] msgs))
                                    {:role "user" :content "2+2"})
                  mono.core/run-chat-complete (fn [_ _] (text-msg "4"))]
      (let [state (atom nil)
            expected-usage {:completes 1 :caches 30 :misses 70 :reasonings 15 :finals 25 :totals 140}]
        (is (= (with-out-str
                 (println lt3 (assoc expected-usage :hit "21.43%"))
                 (println "< 4"))
               (with-out-str (reset! state (mono.core/run-agent-turn test-config [[] (mono.core/init-total-usage 0)] \_)))))
        (is (= [[{:role "user" :content "2+2"} {:role "assistant" :content "4"}]
                expected-usage]
               @state)))))
  (testing "multi-step tool loop accumulates usage across completions"
    (let [n (atom 0)
          state (atom nil)]
      (with-redefs [sh/sh (constantly {:exit 1})
                    mono.core/input (constantly {:role "user" :content "go"})
                    mono.core/run-tool-call (fn [tc] {:role "tool" :tool_call_id (:id tc) :content "ok"})
                    mono.core/run-chat-complete (fn [_ _] (if (<= (swap! n inc) 2) (tool-msg "c" "true") (text-msg "done")))]
        (with-out-str (reset! state (mono.core/run-agent-turn test-config [[] (mono.core/init-total-usage 0)] \_)))
        (is (= 3 @n))
        (is (= {:completes 3 :caches 90 :misses 210 :reasonings 45 :finals 75 :totals 420}
               (second @state))))))
  (testing "run-agent builds config, initializes [messages total-usage], and threads turns"
    (let [turns (atom 0)]
      (with-redefs [mono.core/run-agent-turn
                    (fn [cfg [msgs usage] _]
                      (is (= (first test-config) (first cfg)))
                      (is (= "gpt-test" (nth cfg 2)))
                      (let [next-state [(conj msgs {:role "assistant" :content (str (swap! turns inc))})
                                        (update usage :completes inc)]]
                        (if (= 2 @turns) (reduced next-state) next-state)))]
        (is (= [(conj (mono.core/init-messages mono.core/instruction)
                      {:role "assistant" :content "1"}
                      {:role "assistant" :content "2"})
                (assoc (mono.core/init-total-usage 0) :completes 2)]
               (mono.core/run-agent ["example.com" "PATH" "gpt-test"]))))))
  (testing "-main delegates args directly to run-agent"
    (with-redefs [mono.core/run-agent (fn [args] {:started-with args})]
      (is (= {:started-with '("example.com" "PATH" "gpt-test")}
             (mono.core/-main "example.com" "PATH" "gpt-test"))))))
