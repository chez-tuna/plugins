# Tuna plugins

The default plugins for [Tuna](https://github.com/tunaverse/tuna).

```sh
mkdir -p "${XDG_CONFIG_HOME:-$HOME/.config}/tuna"
curl -fsSL https://raw.githubusercontent.com/tunaverse/plugins/main/init.example.ss > "${XDG_CONFIG_HOME:-$HOME/.config}/tuna/init.ss"
tuna --install
```

## Requirements

Some plugins need other programs installed:

| Plugin | Needs |
|---|---|
| ansi-colors, terminal | Zig 0.16.x (macOS 13) |
| difftastic | difft 0.68 |
| downloads | curl, sha256sum, tar |
| git | git 2.38 |
| grep | rg |
| pi | Pi 1.5.0 |
| processes | Linux 5.4, or macOS 11 |
| system-processes | Linux 5.4 |
| search | libpcre2-8 built with JIT (macOS: Homebrew's pcre2) |
| test-browser | Chromium, Linux |
| voice | CMake 3.18, a C++17 compiler |
| web | CMake 3.13, a C++ compiler, pkg-config, OpenSSL, zlib, brotli and zstd development files (macOS: Homebrew's cmake, pkg-config, openssl@3, brotli, zstd); Chrome 123, Firefox 121 or Safari 17.5 |
| language plugins | the language server each README names |
