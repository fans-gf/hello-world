### Usage: python3 mono.py URL API_KEY MODEL ###

import json
import subprocess
import sys
import urllib.request

### tool call ###

run_bash_cmd_tool = {
    "type": "function",
    "function": {
        "name": "run-bash-cmd",
        "parameters": {
            "type": "object",
            "properties": {
                "cmd": {"type": "string"},
            },
            "required": ["cmd"],
        },
    },
}


def run_bash_cmd(arguments):
    cmd = arguments["cmd"]
    res = subprocess.run(
        ["bash", "-lc", cmd],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )
    return res.stdout


run_tools = {
    "run-bash-cmd": run_bash_cmd,
}


def run_tool_call(tool_call):
    function = run_tools[tool_call["function"]["name"]]
    arguments = json.loads(tool_call["function"]["arguments"])
    return {
        "role": "tool",
        "tool_call_id": tool_call["id"],
        "content": function(arguments),
    }


### chat complete ###


def run_chat_complete(config, messages):
    req_body = {
        "model": config["model"],
        "tools": [run_bash_cmd_tool],
        "messages": messages,
    }
    req_body_str = json.dumps(req_body, ensure_ascii=False).encode("utf-8")
    req = urllib.request.Request(
        config["url"],
        method="POST",
        data=req_body_str,
        headers=config["req_headers_extra"],
    )
    with urllib.request.urlopen(req) as resp:
        resp_body_str = resp.read().decode("utf-8")
        return json.loads(resp_body_str)


### agent loop ###


def user_input():
    return {
        "role": "user",
        "content": input("> "),
    }


def run_agent_turn(config, messages):
    messages.append(user_input())
    while True:
        resp = run_chat_complete(config, messages)
        message = resp["choices"][0]["message"]
        messages.append(message)
        tool_calls = message.get("tool_calls")
        if not tool_calls:
            print("<", message["content"])
            return messages
        messages.extend(map(run_tool_call, tool_calls))


def build_config(url, api_key, model):
    return {
        "url": url,
        "req_headers_extra": {
            "Authorization": f"Bearer {api_key}",
            "Content-Type": "application/json",
        },
        "model": model,
    }


def main(args):
    config = build_config(*args)
    messages = []
    while True:
        messages = run_agent_turn(config, messages)


if __name__ == "__main__":
    main(sys.argv[1:4])
