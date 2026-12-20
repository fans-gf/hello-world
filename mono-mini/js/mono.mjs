/*** Usage: node mono.mjs URL API_KEY MODEL ***/

import { spawnSync } from "node:child_process";
import { createInterface } from "node:readline/promises";

/*** tool call ***/

const runBashCmdTool = {
  type: "function",
  function: {
    name: "run-bash-cmd",
    parameters: {
      type: "object",
      properties: {
        cmd: { type: "string" },
      },
      required: ["cmd"],
    },
  },
};

function runBashCmd(argumentz) {
  const cmd = argumentz.cmd;
  const res = spawnSync("bash", ["-lc", cmd], { encoding: "utf-8" });
  return (res.stdout ?? "") + (res.stderr ?? "");
}

const runTools = {
  "run-bash-cmd": runBashCmd,
};

function runToolCall(toolCall) {
  const funktion = runTools[toolCall.function.name];
  const argumentz = JSON.parse(toolCall.function.arguments);
  return {
    role: "tool",
    tool_call_id: toolCall.id,
    content: funktion(argumentz),
  };
}

/*** chat complete ***/

async function runChatComplete(config, messages) {
  const reqBody = {
    model: config.model,
    tools: [runBashCmdTool],
    messages,
  };
  const reqBodyStr = JSON.stringify(reqBody);
  const resp = await fetch(config.url, {
    method: "POST",
    headers: config.reqHeadersExtra,
    body: reqBodyStr,
  });
  return resp.json();
}

/*** agent loop ***/

const rl = createInterface({ input: process.stdin, output: process.stdout });

async function userInput() {
  return {
    role: "user",
    content: await rl.question("> "),
  };
}

async function runAgentTurn(config, messages) {
  messages.push(await userInput());
  while (true) {
    const resp = await runChatComplete(config, messages);
    const message = resp.choices[0].message;
    messages.push(message);
    const toolCalls = message.tool_calls;
    if (!toolCalls || toolCalls.length === 0) {
      console.log("<", message.content);
      return messages;
    }
    messages.push(...toolCalls.map(runToolCall));
  }
}

function buildConfig(url, apiKey, model) {
  return {
    url: url,
    reqHeadersExtra: {
      Authorization: `Bearer ${apiKey}`,
      "Content-Type": "application/json",
    },
    model: model,
  };
}

async function main(args) {
  const config = buildConfig(...args);
  let messages = [];
  while (true) {
    messages = await runAgentTurn(config, messages);
  }
}

await main(process.argv.slice(2, 5));
