;;; Usage: clj -M[:debug]:test

(ns mono-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [mono]))

(def test-config
  [(str "https://" "example.com" "/v1/chat/completions")
   {"Authorization" "Bearer secret" "Content-Type" "application/json"}
   "gpt-test"])

(defn tool-msg [id cmd]
  {:choices [{:message {:role "assistant"
                        :tool_calls [{:id id
                                      :function {:name "run-bash-cmd"
                                                 :arguments (json/write-str {:cmd cmd})}}]}}]})

(defn text-msg [content]
  {:choices [{:message {:role "assistant" :content content}}]})

(deftest tools-and-hooks-test
  (testing "tool schema, before/after hooks, and bash runner"
    (is (= ["run-bash-cmd" ["cmd"]]
           [(get-in mono/tools [0 :function :name])
            (get-in mono/tools [0 :function :parameters :required])]))

    (let [res (atom nil)]
      (is (= ["<<< ls\n>>> [ Enter ] " "ls"]
             [(with-out-str (with-in-str "\n" (reset! res (mono/before "ls"))))
              @res])))

    (let [res (atom nil)]
      (is (= [">>> ok\n" "ok"]
             [(with-out-str (reset! res (mono/after "ok")))
              @res])))

    (with-redefs [mono/before identity
                  mono/after identity
                  sh/sh (fn [& args]
                          (is (= ["bash" "-lc" "echo hi"] args))
                          {:out "out\n" :err "err"})]
      (is (= "out\nerr" ((:run-bash-cmd mono/run-tools) {:cmd "echo hi"}))))

    (with-redefs [mono/run-tools {:run-bash-cmd #(str "ran:" (:cmd %))}]
      (is (= {:role "tool" :tool_call_id "c1" :content "ran:ls"}
             (mono/run-tool-call {:id "c1" :function {:name "run-bash-cmd" :arguments "{\"cmd\":\"ls\"}"}})))))

  (testing "build-req-body, debug, and build-config"
    (let [msgs [{:role "user" :content "Hi"}]]
      (is (= {:model "gpt-test" :tools mono/tools :messages msgs}
             (mono/build-req-body "gpt-test" msgs))))

    (is (= "payload" (mono/debug "payload")))

    (let [[url headers model] (mono/build-config ["example.com" "PATH" "gpt-test"])]
      (is (= (first test-config) url))
      (is (= "application/json" (headers "Content-Type")))
      (is (some? (re-find #"^Bearer " (headers "Authorization"))))
      (is (= "gpt-test" model)))))

(deftest http-and-io-test
  (testing "run-chat-complete sends POST, spies on req/resp with debug, and parses JSON"
    (let [req* (atom nil)
          debug-items (atom [])
          resp-json (json/write-str (text-msg "Done"))
          client (proxy [java.net.http.HttpClient] []
                   (send [req _]
                     (reset! req* req)
                     (reify java.net.http.HttpResponse
                       (body [_] resp-json))))]
      (with-redefs [mono/client client
                    mono/debug (fn [item]
                                 (swap! debug-items conj item)
                                 item)]
        (is (= "Done" (get-in (mono/run-chat-complete test-config [{:role "user" :content "Hi"}])
                              [:choices 0 :message :content])))
        (is (= 2 (count @debug-items)))
        (is (= {:model "gpt-test" :tools mono/tools :messages [{:role "user" :content "Hi"}]}
               (json/read-str (first @debug-items) :key-fn keyword)))
        (is (= resp-json (second @debug-items)))
        (is (= (first test-config) (str (.uri ^java.net.http.HttpRequest @req*))))
        (is (= "POST" (.method ^java.net.http.HttpRequest @req*)))
        (is (= ["Bearer secret"] (.allValues (.headers ^java.net.http.HttpRequest @req*) "Authorization")))
        (is (= ["application/json"] (.allValues (.headers ^java.net.http.HttpRequest @req*) "Content-Type"))))))

  (testing "input and output (with glow and fallback)"
    (is (= ["> " {:role "user" :content "cmd"}]
           (let [res (atom nil)]
             [(with-out-str (with-in-str "cmd\n" (reset! res (mono/input))))
              @res])))

    (with-redefs [sh/sh (fn [& args]
                          (if (= ["bash" "-lc" "command -v glow"] args)
                            {:exit 0}
                            (do (is (= ["glow" "-" :in "hi"] args))
                                {:out "rendered-hi"})))]
      (let [res (atom nil)]
        (is (= ["< rendered-hi\n" [{:role "assistant" :content "hi"}]]
               [(with-out-str (reset! res (mono/output "hi" [{:role "assistant" :content "hi"}])))
                @res]))))

    (with-redefs [sh/sh (fn [& _] {:exit 1})]
      (let [res (atom nil)]
        (is (= ["< hi\n" [{:role "assistant" :content "hi"}]]
               [(with-out-str (reset! res (mono/output "hi" [{:role "assistant" :content "hi"}])))
                @res]))))))

(deftest agent-loop-and-main-test
  (testing "single turn without tool calls"
    (with-redefs [sh/sh (constantly {:exit 1})
                  mono/input (constantly {:role "user" :content "2+2"})
                  mono/run-chat-complete (fn [_ _] (text-msg "4"))]
      (let [history (atom nil)]
        (is (= "< 4\n" (with-out-str (reset! history (mono/run-agent-turn test-config [] \_)))))
        (is (= [{:role "user" :content "2+2"} {:role "assistant" :content "4"}] @history)))))

  (testing "multi-step tool loop until final text reply"
    (let [n (atom 0)]
      (with-redefs [sh/sh (constantly {:exit 1})
                    mono/input (constantly {:role "user" :content "go"})
                    mono/run-tool-call (fn [tc] {:role "tool" :tool_call_id (:id tc) :content "ok"})
                    mono/run-chat-complete (fn [_ _] (if (<= (swap! n inc) 2) (tool-msg "c" "true") (text-msg "done")))]
        (is (= "< done\n" (with-out-str (mono/run-agent-turn test-config [] \_))))
        (is (= 3 @n)))))

  (testing "run-agent threads mono/instruction through turns"
    (let [turns (atom 0)]
      (with-redefs [mono/run-agent-turn
                    (fn [cfg msgs _]
                      (is (= test-config cfg))
                      (let [next-msgs (conj msgs {:role "assistant" :content (str (swap! turns inc))})]
                        (if (= 2 @turns) (reduced next-msgs) next-msgs)))]
        (is (= [mono/instruction
                {:role "assistant" :content "1"}
                {:role "assistant" :content "2"}]
               (mono/run-agent test-config))))))

  (testing "-main builds config and delegates to run-agent"
    (with-redefs [mono/run-agent (fn [cfg] {:started-with cfg})]
      (let [res (mono/-main "example.com" "PATH" "gpt-test")]
        (is (= (first test-config) (first (:started-with res))))
        (is (= "gpt-test" (nth (:started-with res) 2)))))))
