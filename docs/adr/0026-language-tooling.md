# 26. Language servers and tooling per language

Date: 2026-12-04

## Status

Accepted. Adds Bash to the eglot list of [ADR 9](0009-tree-sitter-and-eglot.md).

## Context

The user writes Bash, C, C++, Lua, Python and Rust. ADR 9 starts eglot
in most of them, but Bash was not in the list, no Python server was
installed, and nothing said what to install or how to set up a project.

Emacs 31.1's `eglot-server-programs` already knows a server for each:
`bash-language-server` for `bash-ts-mode` and `sh-mode`, clangd for C
and C++, and for Python the first found of `rass python`, pylsp,
basedpyright, pyright, pyrefly, ty, jedi and ruff.

Options per language:

- **Python.** ty (Astral, 1.0 on 1 December 2026, Rust, low memory)
  has no formatter; ruff server formats and lints but has no
  navigation; basedpyright has the most mature type checks but runs on
  Node and uses several times the memory. eglot runs one server per
  buffer; [rassumfrassum](https://github.com/joaotavora/rassumfrassum)
  (`rass`, by eglot's author) joins several into one, and
  `rass python` is ty plus ruff. It is young ("early days").
- **Bash.** bash-language-server gives shellcheck errors, shfmt
  formatting and navigation, at the cost of a Node process per
  project. The built-in `sh-shellcheck-flymake` gives errors only,
  and would be the one flymake use outside eglot.
- **C and C++.** Xcode's clangd is 21, Homebrew's llvm 23 (keg-only).
  clangd indexes the project in the background by default.
- **Rust.** rust-analyzer can run clippy instead of `cargo check` on
  save: stricter, slower on large workspaces.
- **Lua.** lua-language-server formats on its own (EmmyLuaCodeStyle);
  stylua is more common but eglot cannot call it.
- **Environment.** envrc.el would load each project's direnv
  environment; ty and basedpyright find `.venv` themselves.

## Decision

- Start eglot in `bash-ts-mode` too, not in `sh-mode`. Tested on Emacs
  31.1: `.sh` files and `#!/bin/sh` or `#!/bin/bash` scripts open in
  `bash-ts-mode`; zsh scripts stay in `sh-mode`, and the Bash server
  would misread them.
- Python through `rass python` (ty + ruff), so `SPC c f` formats and
  `SPC c o` organizes imports with no code here. eglot already tries it
  first, so nothing is pinned.
- clangd from `PATH`, with its defaults (background index, header
  insertion): the config stays the same on Linux.
- Rust keeps `cargo check`; clippy is set per project in
  `.dir-locals.el`.
- Lua formats with the server, styled by `.editorconfig`.
- No direnv package for now.
- Builds and tests run with `SPC p c`, with a per-project
  `compile-command` in `.dir-locals.el`.
- What to install and how to set up a project is in
  [docs/LANGUAGES.md](../LANGUAGES.md).

## Consequences

One line of configuration. Opening a shell script starts a Node
server, and a warning shows until `bash-language-server` is installed.
The same holds in Python until `rass` or another server is installed.
If rass breaks, removing it from `PATH` falls back to ty or another
installed server. Zsh scripts get no server. The Lua recipe for
OpenResty and Kong (`.luarc.json`) was tested with lua-language-server
3.19.2: it removed the `ngx` and `kong` warnings and kept the real one.
