# server

Lets programs outside Tuna run Scheme code in it, as Emacs's server lets `emacsclient` do. Tuna listens on a socket file named by its data folder, in a folder only the user can open, and puts its path in `TUNA_SOCKET`, so every program it starts reaches it, however many Tunas run. Each connection is a `jsonrpc` connection of one message per line, and every connection's messages go to one events log, `*server events*`.

`tuna --remote EXPR...` evaluates the code, or standard input when no EXPR is given, as the REPL or with `--module=NAME` inside a module, prints what it writes as it comes and then its values, and exits 1 when the code raises. It reaches the Tuna that `--to=PID`, `--to=PATH` or `TUNA_SOCKET` names, and never one it chose itself: with none named it lists the running Tunas and exits 2. `--list` lists them; `--wait` waits until the Tuna accepts, as after `(restart)`. Ctrl-C cancels the evaluation; a second Ctrl-C closes the connection. The client refuses a socket whose folder or whose listener is another user's.

A client keeps its side of the connection open until its answers come: the server takes the end of a client's input as the end of the connection and cancels what it was evaluating, so `printf … | socat - UNIX-CONNECT:…`, which closes its side at the end of its input, gets no answer. `tuna --remote` is the client to use.

`tuna --remote --mcp` serves the tools `tuna_eval` and `tuna_list` over the Model Context Protocol on standard input and output, for coding agents:

```sh
pi mcp add tuna --exposure direct -- tuna --remote --mcp
claude mcp add --scope user tuna -- tuna --remote --mcp
```
