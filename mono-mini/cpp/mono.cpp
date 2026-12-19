/*** # headers-only: cpp-httplib nlohmann-json cpp-subproess
     $ g++ -std=c++20 -O2 -DCPPHTTPLIB_OPENSSL_SUPPORT mono.cpp -lssl -lcrypto -lpthread -o mono
     # Usage: mono URL API_KEY MODEL ***/

#include "httplib.h"
#include "json.hpp"
#include "subprocess.hpp"
#include <array>
#include <cstdio>
#include <functional>
#include <iostream>
#include <map>
#include <memory>
#include <string>
#include <utility>
#include <vector>

/*** tool call ***/

using json = nlohmann::json;

const json run_bash_cmd_tool = {
    {"type", "function"},
    {"function",
     {{"name", "run-bash-cmd"},
      {"parameters",
       {{"type", "object"},
        {"properties", {{"cmd", {{"type", "string"}}}}},
        {"required", {"cmd"}}}}}}};

namespace sp = subprocess;

std::string run_bash_cmd(const json &args) {
    std::string cmd = args.value("cmd", "");
    auto out = sp::Popen({"bash", "-lc", cmd}, sp::output{sp::PIPE},
                         sp::error{sp::STDOUT})
                   .communicate()
                   .first;
    return std::string(out.buf.begin(), out.buf.end());
}

const std::map<std::string, std::function<std::string(const json &)>>
    run_tools = {{"run-bash-cmd", run_bash_cmd}};

json run_tool_call(const json &tool_call) {
    auto function = run_tools.at(tool_call["function"]["name"]);
    json arguments =
        json::parse(tool_call["function"]["arguments"].get<std::string>());
    return {{"role", "tool"},
            {"tool_call_id", tool_call["id"]},
            {"content", function(arguments)}};
}

/*** chat complete ***/

struct Config {
    httplib::Client client;
    std::string path;
    httplib::Headers req_headers_extra;
    std::string model;
};

json run_chat_complete(Config &config, const std::vector<json> &messages) {
    json req_body = {{"model", config.model},
                     {"tools", json::array({run_bash_cmd_tool})},
                     {"messages", messages}};
    auto req_body_str = req_body.dump();
    auto resp = config.client.Post(config.path, config.req_headers_extra,
                                   req_body_str, "application/json");
    return json::parse(resp->body);
}

/*** agent loop ***/

json user_input() {
    std::cout << "> " << std::flush;
    std::string line;
    std::getline(std::cin, line);
    return {{"role", "user"}, {"content", line}};
}

void run_agent_turn(Config &config, std::vector<json> &messages) {
    messages.push_back(user_input());
    while (true) {
        json resp = run_chat_complete(config, messages);
        json message = resp["choices"][0]["message"];
        messages.push_back(message);
        if (!message.contains("tool_calls") ||
            message["tool_calls"].is_null() || message["tool_calls"].empty()) {
            std::cout << "< " << message.value("content", "") << "\n";
            return;
        }
        for (const auto &tool_call : message["tool_calls"]) {
            messages.push_back(run_tool_call(tool_call));
        }
    }
}

std::pair<std::string, std::string> split_url(const std::string &url) {
    auto scheme_end = url.find("://");
    auto path_start =
        url.find('/', scheme_end == std::string::npos ? 0 : scheme_end + 3);
    if (path_start == std::string::npos) {
        return {url, "/"};
    }
    return {url.substr(0, path_start), url.substr(path_start)};
}

int main(int argc, char *argv[]) {
    auto [base_url, path] = split_url(argv[1]);
    Config config{httplib::Client(base_url),
                  path,
                  {{"Authorization", std::string("Bearer ") + argv[2]}},
                  argv[3]};
    config.client.set_keep_alive(true);
    std::vector<json> messages;
    while (true) {
        run_agent_turn(config, messages);
    }
    return 0;
}
