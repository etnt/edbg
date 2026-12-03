---
name: edbg-mcp
description: Set up and run the edbg MCP server to trace Erlang functions. Use when connecting Pi or VS Code to an edbg node, diagnosing connection problems, or collecting and reading trace results.
---

# Run the edbg MCP server

The Python MCP server forwards tool calls to the edbg REST API on the Erlang node. Read the [MCP README](../../../mcp/README.md) for VS Code configuration and server options.

## Start the REST API

1. Identify the Erlang node the user wants to trace. Make sure that edbg is loaded on that node.
2. If the API is not already running, run `edbg:start_api().` in that node's Erlang shell. For a different port, run `edbg:start_api(Port).` with the chosen port number.
3. From the host that runs the Python server, make sure that the API returns JSON with a `running` field:

   ```bash
   curl -fsS http://127.0.0.1:4242/api/trace/status
   ```

Use the chosen port in the URL if it differs from 4242. Keep the API local. It listens on `127.0.0.1` and does not authenticate requests. Do not start a separate Erlang node to trace an existing one.

## Connect the MCP client

If the edbg tools are already available, call `get_trace_status` before changing the client configuration. Otherwise, use Python 3.10 or later. Run these commands from the repository root:

```bash
python3 -m venv mcp/.venv
mcp/.venv/bin/python -m pip install -r mcp/requirements.txt
```

For Pi, use stdio so that Pi launches the Python server. Pi does not support this server's legacy SSE transport. If there is no project entry for edbg, run this command from the repository root:

```bash
pi mcp add edbg --local --env EDBG_URL=http://127.0.0.1:4242 -- \
  "$PWD/mcp/.venv/bin/python" "$PWD/mcp/edbg_mcp_server.py" --transport stdio
```

If an entry already exists, inspect it before replacing it. Set `EDBG_URL` to the REST API base URL without `/api`. In a trusted Pi project, use `pi mcp list` or `/mcp` to inspect the connection. If you change the configuration outside a running Pi session, run `/reload`.

In Pi, use `searchTools("trace", { namespace: "edbg" })` in codemode to find the tools. Call `get_trace_status` to test the full connection. A client can list the tools even when the Erlang API is down. If the tool returns a connection error, repeat the read-only API request above and compare its URL with `EDBG_URL`.

## Collect and read a trace

1. Call `get_trace_status`. If a trace is active, wait or ask the user before replacing it. Starting a new trace stops the active trace.
2. Call `start_trace` only when the user requests tracing. Use specific modules, a short duration, and a message limit. Example arguments: `{"modules":["my_app_worker"],"trace_time":5,"max_msgs":200}`. Replace the example module with the target module. Tracing adds runtime overhead. Leave `memory` and `send_receive` off unless needed.
3. Run the operation the user wants to observe while the trace is active. Wait for the trace to finish. Use `stop_trace` only if you need to end this trace early.
4. When `get_trace_status` reports `running: false`, call `get_trace_summary` first. Use `get_trace_result` for individual entries. Start with `{"offset":0,"limit":20,"format":"brief"}`. Advance the offset by the number of entries returned until you reach `total` or have enough data.
5. Use `format: "text"` only when you need arguments or return values. Treat trace data as potentially sensitive. Do not repeat secrets or personal data in the response.

Use `get_trace_config` to inspect the current configuration when needed. Use `set_trace_config` only if the user requests a configuration change.
