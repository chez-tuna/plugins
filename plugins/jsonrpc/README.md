# jsonrpc

JSON-RPC 2.0 with a program over its standard input and output, in `Content-Length` frames, as language servers speak it, or one message per line, as ACP agents and MCP servers speak it. A request pauses its task until the answer comes; the program's own requests and notifications reach the procedures given with `jsonrpc:handlers`. Messages are read and parsed in a job with the chez-json-rpc libraries, and each connection keeps an events log of what it sent and received and of its program's standard error.

A connection for a user process, started with `jsonrpc:start-for-user`, runs on when the module following it reloads or `jsonrpc` itself reloads; the module finds it again with `jsonrpc:find` and follows it with `jsonrpc:follow!` from an output offset it saved, and answers to requests no task waits for any more reach its `orphan` clause.
