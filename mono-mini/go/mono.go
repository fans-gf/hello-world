/*** Usage: go run mono.go URL API_KEY MODEL ***/

package main

import (
	"bufio"
	"bytes"
	"encoding/json"
	"fmt"
	"io"
	"net/http"
	"os"
	"os/exec"
)

/*** tool call ***/

type Function struct {
	Name       string         `json:"name"`
	Parameters map[string]any `json:"parameters"`
}

type Tool struct {
	Type     string   `json:"type"`
	Function Function `json:"function"`
}

var runBashCmdTool = Tool{
	Type: "function",
	Function: Function{
		Name: "run-bash-cmd",
		Parameters: map[string]any{
			"type": "object",
			"properties": map[string]any{
				"cmd": map[string]any{"type": "string"},
			},
			"required": []string{"cmd"},
		},
	},
}

var runTools = map[string]func(map[string]any) string{
	"run-bash-cmd": func(args map[string]any) string {
		cmd, _ := args["cmd"].(string)
		res, _ := exec.Command("bash", "-lc", cmd).CombinedOutput()
		return string(res)
	},
}

type ToolCall struct {
	Id       string `json:"id"`
	Type     string `json:"type,omitempty"`
	Function struct {
		Name      string `json:"name"`
		Arguments string `json:"arguments"`
	} `json:"function"`
}

type Message struct {
	Role       string     `json:"role"`
	Content    string     `json:"content,omitempty"`
	ToolCalls  []ToolCall `json:"tool_calls,omitempty"`
	ToolCallId string     `json:"tool_call_id,omitempty"`
}

func runToolCall(toolCall ToolCall) Message {
	function := runTools[toolCall.Function.Name]
	var argumentsMap map[string]any
	json.Unmarshal([]byte(toolCall.Function.Arguments), &argumentsMap)
	return Message{
		Role:       "tool",
		ToolCallId: toolCall.Id,
		Content:    function(argumentsMap),
	}
}

/*** chat complete ***/

type Config struct {
	Url             string
	ReqHeadersExtra map[string]string
	Model           string
}

type ReqBody struct {
	Model    string    `json:"model"`
	Tools    []Tool    `json:"tools"`
	Messages []Message `json:"messages"`
}

type RespBody struct {
	Choices []struct {
		Message Message `json:"message"`
	} `json:"choices"`
}

var client = &http.Client{}

func runChatComplete(config Config, messages []Message) RespBody {
	reqBody := ReqBody{
		Model:    config.Model,
		Tools:    []Tool{runBashCmdTool},
		Messages: messages,
	}
	var reqBodyBuf bytes.Buffer
	e := json.NewEncoder(&reqBodyBuf)
	e.SetEscapeHTML(false)
	e.Encode(reqBody)
	req, _ := http.NewRequest("POST", config.Url, &reqBodyBuf)
	for k, v := range config.ReqHeadersExtra {
		req.Header.Set(k, v)
	}
	resp, _ := client.Do(req)
	defer resp.Body.Close()
	respBodyBuf, _ := io.ReadAll(resp.Body)
	var respBody RespBody
	json.Unmarshal(respBodyBuf, &respBody)
	return respBody
}

/*** agent loop ***/

var scanner = bufio.NewScanner(os.Stdin)

func userInput() Message {
	fmt.Print("> ")
	scanner.Scan()
	return Message{
		Role:    "user",
		Content: scanner.Text(),
	}
}

func runAgentTurn(config Config, messages []Message) []Message {
	messages = append(messages, userInput())
	for {
		resp := runChatComplete(config, messages)
		message := resp.Choices[0].Message
		messages = append(messages, message)
		if len(message.ToolCalls) == 0 {
			fmt.Println("<", message.Content)
			return messages
		}
		for _, toolCall := range message.ToolCalls {
			messages = append(messages, runToolCall(toolCall))
		}
	}
}

func buildConfig(url, apiKey, model string) Config {
	return Config{
		Url: os.Args[1],
		ReqHeadersExtra: map[string]string{
			"Authorization": "Bearer " + os.Args[2],
			"Content-Type":  "application/json",
		},
		Model: os.Args[3],
	}
}

func main() {
	config := buildConfig(os.Args[1], os.Args[2], os.Args[3])
	var messages []Message
	for {
		messages = runAgentTurn(config, messages)
	}
}
