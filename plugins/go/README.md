# go

The major modes for Go, `go.mod` and `go.work` files. It declares the languages `"go"`, `"go.mod"` and `"go.work"` with `languages`, each with its own grammar. Their buffers indent with tabs, as gofmt writes Go. Their language server is gopls: `pkgs.gopls` in Home Manager, or `go install golang.org/x/tools/gopls@latest`.
