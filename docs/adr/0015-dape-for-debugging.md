# 15. Dape for debugging

Date: 2026-11-28

## Status

Accepted

## Context

Dape (GNU ELPA, 0.28.0 in October 2026) is a Debug Adapter Protocol
client whose only dependency is the built-in jsonrpc; it pairs with
eglot. dap-mode needs lsp-mode; gud covers only gdb-style debuggers.

Dape keeps two files in `user-emacs-directory` by default, the adapter
directory and the breakpoints file, which would land in this repository.
Only `dape` and its breakpoint mode are autoloaded. Xcode ships
`lldb-dap`, but outside `PATH`.

Tested on the reference machine: a C program built with `-g` stopped at
a breakpoint after 0.8 s through Xcode's `lldb-dap`, with locals shown.
Breakpoints in files under `/tmp` were not hit, because `/tmp` is a
symbolic link on macOS and the paths did not match. repeat-mode's
`post-command-hook` costs nothing measurable (300 `j` moves: 0.132 s
with and without it).

## Decision

- Use dape, with its adapter directory and breakpoints file in `var/`,
  its default layout (info buffers on the left) and its inline values.
- Put its commands on `SPC d`, with dape's own letters, and declare them
  in `:commands` so the first key loads dape.
- Turn on repeat-mode, so stepping keys repeat without the leader.
- On macOS, when `lldb-dap` is not on `PATH`, use the one `xcrun` finds,
  looked up once when dape loads.
- Add an `lldb-dap-rust` configuration that loads Rust's lldb helpers,
  so `Vec` and `String` show their contents. rustc is asked for the
  sysroot when a session starts, not at load.

## Consequences

Debuggers are installed per machine: lldb-dap for C, C++ and Rust,
delve for Go, debugpy per Python project. repeat-mode also turns on the
repeat keys of other commands.
