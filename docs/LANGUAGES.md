# Languages: what to install

How to set up Bash, C, C++, Lua, Python and Rust, with a short note
on the others. Emacs talks to a
language server for each language through eglot, so the same keys work
everywhere:

| Need | Keys |
|---|---|
| Go to definition / references | `gd` / `SPC c D` |
| Format the file | `SPC c f` |
| Errors in this buffer / project | `SPC c x` / `SPC c X` |
| Fix the error at point | `SPC c a` |
| Rename a symbol | `SPC c r` |
| Build or run tests | `SPC p c` |

eglot starts by itself in these languages when it finds the server on
`PATH`. Without it, opening a file shows a one-line warning. Install
only the languages you use. Debuggers are in [DEBUGGING.md](DEBUGGING.md).

| Language | Server | Formats with | Errors from |
|---|---|---|---|
| Bash | bash-language-server | shfmt | shellcheck |
| C, C++ | clangd | clangd (`.clang-format`) | clangd, clang-tidy |
| Lua | lua-language-server | the server (`.editorconfig`) | the server |
| Python | rass (ty + ruff) | ruff | ty, ruff |
| Rust | rust-analyzer | rustfmt | `cargo check` |
| Go, JavaScript, TypeScript | see the end | the server | the server |

Status of each recipe:

- **Tested:** run on the reference Mac (Emacs 31.1).
- **From docs:** taken from the tools' documentation, not run here.

---

## Bash

*Status: tested (modes), from docs (server)*

```bash
brew install bash-language-server shellcheck shfmt
```

On Linux: `npm install -g bash-language-server`, and `shellcheck` and
`shfmt` from your distribution.

The server starts in `.sh` files, `#!/bin/sh` and `#!/bin/bash`
scripts, with or without an extension. Zsh scripts (`.zsh`, `.zshrc`,
`#!/bin/zsh`) get no server: none supports zsh. shfmt reads
`.editorconfig` for the indent.

## C and C++

*Status: from docs*

clangd comes with Xcode (`xcode-select --install`). For a newer one,
`brew install llvm` and put `$(brew --prefix llvm)/bin` first on `PATH`.
On Linux, install `clangd` from your distribution.

clangd needs to know how each file is compiled, from a
`compile_commands.json` at the project root:

- CMake: configure with `-DCMAKE_EXPORT_COMPILE_COMMANDS=ON`, then link
  the file from the build directory:
  `ln -s build/compile_commands.json .`
- make: `bear -- make` (`brew install bear`).

Without it, clangd guesses the flags and many includes fail. It indexes
the whole project in the background, so references cover every file;
the index goes to `.cache/clangd/` in the project. Formatting follows
the nearest `.clang-format`; no `clang-format` binary is needed.

## Lua

*Status: tested (`.luarc.json`)*

```bash
brew install lua-language-server
```

On Linux, take a release from
[LuaLS](https://github.com/LuaLS/lua-language-server/releases).

The server formats on its own; put the style in `.editorconfig`
([options](https://github.com/CppCXY/EmmyLuaCodeStyle/blob/master/lua.template.editorconfig)).

For OpenResty and Kong plugins, put a `.luarc.json` at the project
root, so `ngx` and `kong` are not reported as undefined:

```json
{
  "runtime.version": "LuaJIT",
  "diagnostics.globals": ["kong"],
  "workspace.library": ["${3rd}/OpenResty/library"],
  "workspace.checkThirdParty": false
}
```

`${3rd}/OpenResty/library` ships with the server and describes `ngx`.
There is no such library for `kong`: it is only declared as a global,
so its functions are not checked.

## Python

*Status: from docs*

```bash
uv tool install rassumfrassum ty ruff
```

Or `brew install ty ruff` and `pip install rassumfrassum`.

[rass](https://github.com/joaotavora/rassumfrassum) runs two servers as
one: [ty](https://docs.astral.sh/ty/) for completion, definitions and
type errors, [ruff](https://docs.astral.sh/ruff/) for lint errors,
formatting and organizing imports (`SPC c o`). eglot picks it first
when it is on `PATH`; otherwise it falls back to the next server it
finds (pylsp, basedpyright, pyright, ty, ...). `SPC u SPC c l` lets
you choose.

ty finds the project's `.venv` by itself, and an active
`VIRTUAL_ENV`. Set other paths in `pyproject.toml` under `[tool.ty]`.

## Rust

*Status: from docs*

```bash
rustup component add rust-analyzer rustfmt clippy
```

rust-analyzer runs `cargo check` on save. For clippy's stricter lints
in one project, add a `.dir-locals.el` at its root:

```elisp
((rust-ts-mode
  . ((eglot-workspace-configuration
      . (:rust-analyzer (:check (:command "clippy")))))))
```

Clippy is slower than `cargo check` on large workspaces, which is why it
is per project. `M-x eglot-show-workspace-configuration` shows what the
server receives.

## Other languages

*Status: from docs*

eglot also starts by itself in Go, JavaScript, TypeScript and TSX:

```bash
brew install gopls
npm install -g typescript typescript-language-server
```

On Linux, use your distribution's `gopls`.

---

## Build and test commands

`SPC p c` runs a command at the project root and offers the last one
again. To give a project its own command, add to its `.dir-locals.el`:

```elisp
((nil . ((compile-command . "cargo test"))))
```

Emacs applies both `.dir-locals.el` examples on this page without
asking: it treats these values as safe.
