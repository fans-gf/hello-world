;;; Usage: clj -M:test

(ns mono-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [mono]))

(def base-args ["example.com" "PATH" "gpt-test" "5"])

(defn tool-msg [id cmd]
  {:choices [{:message {:role "assistant"
                        :tool_calls [{:id id
                                      :function {:name "run-bash-cmd"
                                                 :arguments (json/write-str {:cmd cmd})}}]}}]})

(defn text-msg [content]
  {:choices [{:message {:role "assistant" :content content}}]})

(deftest tools-and-schema-test
  (is (= ["run-bash-cmd" ["cmd"]]
         [(get-in mono/run-bash-cmd-schema [:function :name])
          (get-in mono/run-bash-cmd-schema [:function :parameters :required])]))

  (with-redefs [sh/sh (fn [& args]
                        (is (= ["bash" "-lc" "echo hi"] args))
                        {:out "out\n" :err "err"})]
    (is (= "out\nerr" ((:run-bash-cmd mono/tools) {:cmd "echo hi"}))))

  (with-redefs [mono/tools {:run-bash-cmd #(str "ran:" (:cmd %))}]
    (is (= {:role "tool" :tool_call_id "c1" :content "ran:ls"}
           (mono/run-tool-call {:id "c1" :function {:name "run-bash-cmd" :arguments "{\"cmd\":\"ls\"}"}})))))

(deftest http-and-io-test
  (let [req* (atom nil)
        client (proxy [java.net.http.HttpClient] []
                 (send [req _]
                   (reset! req* req)
                   (reify java.net.http.HttpResponse
                     (body [_] (json/write-str (text-msg "Done"))))))]
    (with-redefs [mono/client client]
      (is (= "Done" (get-in (mono/run-chat-complete base-args [{:role "user" :content "Hi"}])
                            [:choices 0 :message :content])))
      (is (= (str "https://" (first base-args) "/v1/chat/completions")
             (str (.uri ^java.net.http.HttpRequest @req*))))
      (is (= "POST" (.method ^java.net.http.HttpRequest @req*)))
      (is (= ["application/json"] (.allValues (.headers ^java.net.http.HttpRequest @req*) "Content-Type")))
      (is (some? (first (.allValues (.headers ^java.net.http.HttpRequest @req*) "Authorization"))))))

  (is (= ["> " "cmd"]
         (let [res (atom nil)]
           [(with-out-str (with-in-str "cmd\n" (reset! res (mono/input))))
            @res])))

  (is (= ["< hi\n" [{:role "assistant" :content "hi"}]]
         (let [res (atom nil)]
           [(with-out-str (reset! res (mono/output "hi" [{:role "assistant" :content "hi"}])))
            @res])))

  (testing "system exit test"
    (let [{:keys [exit]}
          (sh/sh "bash" "-lc" "clj -M -e \"(require 'mono) (mono/run-chat-complete [[nil \"NOT_A_ENV\" nil nil] nil])")]
      (is (= 2 exit)))))

(deftest agent-turn-and-limits-test
  (testing "direct reply without tool calls"
    (with-redefs [mono/input (constantly "2+2")
                  mono/run-chat-complete (fn [_ _] (text-msg "4"))]
      (let [history (atom nil)]
        (is (= "< 4\n" (with-out-str (reset! history (mono/run-agent-turn base-args [] \_)))))
        (is (= [{:role "user" :content "2+2"} {:role "assistant" :content "4"}] @history)))))

  (testing "inf (< 0): allows unbounded tool rounds"
    (let [n (atom 0)]
      (with-redefs [mono/input (constantly "go")
                    mono/run-tool-call (fn [tc] {:role "tool" :tool_call_id (:id tc) :content "ok"})
                    mono/run-chat-complete (fn [_ _] (if (<= (swap! n inc) 3) (tool-msg "c" "true") (text-msg "done")))]
        (is (= "< done\n" (with-out-str (mono/run-agent-turn (assoc base-args 3 "-1") [] \_))))
        (is (= 4 @n)))))

  (testing "off (= 0) and norm (> 0): halts at exact round limit"
    (doseq [[limit expected-runs] [["0" 0] ["2" 2]]]
      (let [runs (atom 0)]
        (with-redefs [mono/input (constantly "loop")
                      mono/run-max-tool-calls (fn [[_ _ _ max-calls] i]
                                                (let [max-calls (Long/parseLong max-calls)]
                                                  (when (and (nat-int? max-calls) (= i max-calls))
                                                    (throw (ex-info "exit-2" {:i i})))))
                      mono/run-tool-call (fn [tc] (swap! runs inc) {:role "tool" :tool_call_id (:id tc) :content "ok"})
                      mono/run-chat-complete (fn [_ _] (tool-msg "c" "true"))]
          (is (= {:i (Long/parseLong limit)}
                 (try (mono/run-agent-turn (assoc base-args 3 limit) [] \_)
                      nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))))
          (is (= expected-runs @runs))))))

  (testing "system exit test"
    (doseq [[max-tool-calls i] [[\_ 0] ["0" 0] ["3" 3]]]
      (let [{:keys [exit]}
            (sh/sh "bash" "-lc"
                   (format "clj -M -e \"(require 'mono) (mono/run-max-tool-calls [nil nil nil \"%s\"] %d)" max-tool-calls i))]
        (is (= 2 exit))))))

(deftest main-test
  (let [turns (atom 0)]
    (with-redefs [mono/run-agent-turn
                  (fn [args msgs _]
                    (is (= ["example.com" "KEY" "m" "-1"] args))
                    (let [next-msgs (conj msgs {:role "assistant" :content (str (swap! turns inc))})]
                      (if (= 2 @turns) (reduced next-msgs) next-msgs)))]
      (is (= [{:role "system" :content "Your are bash specialist."}
              {:role "assistant" :content "1"}
              {:role "assistant" :content "2"}]
             (mono/-main "example.com" "KEY" "m" "-1"))))))
