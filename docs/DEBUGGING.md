# Debugging

How to debug C, C++, Rust, Python and Lua with this Emacs. Debugging
goes through [dape](https://github.com/svaante/dape), which talks to a
separate debugger program (a *debug adapter*) for each language. Install
the adapters below once per machine.

Status of each recipe:

- **Tested:** run on the reference Mac (Emacs 31.1, Xcode `lldb-dap`).
- **From docs:** taken from the tools' documentation, not run here.

---

## The flow

1. Build the program with debug information (see each language).
2. Open a source file of the project and put the cursor on a line.
3. `SPC d b`: toggle a breakpoint (a marker in the fringe, or `B` in the
   margin).
4. `SPC d d`: start. Emacs asks for a configuration such as
   `lldb-dap :program "target/debug/app"`. `TAB` completes the names; the
   history (`M-p`) brings back the last ones.
5. When it stops, step with `SPC d n` (next line), `SPC d s` (step in),
   `SPC d o` (step out), `SPC d c` (continue). After the first step,
   `n`, `s`, `o`, `c` work alone until you press another key.
6. `SPC d q`: quit the session.

While stopped:

| Where | What |
|---|---|
| Left column | locals and watches, call stack, breakpoints, threads |
| Bottom | the REPL: type `next`, `continue`, a variable name, or a raw debugger command after a space |
| Next to the code | values of the variables on the current and previous line |
| `SPC d x` | evaluate an expression |
| `SPC d w` | watch the symbol at point |
| `SPC d l` / `SPC d e` | log message / condition on a breakpoint |
| `SPC d u` | run until the cursor line |

Options you can add to the configuration string: `:args ["--flag"
"value"]`, `:cwd "subdir"`, `:stopOnEntry t`, and for the
command, `command "/path/to/adapter"`.

---

## C and C++

Build with `-g -O0` (for CMake: `-DCMAKE_BUILD_TYPE=Debug`).

| | macOS | Linux |
|---|---|---|
| Adapter | `lldb-dap`, part of Xcode or the Command Line Tools (`xcode-select --install`). This config finds it through `xcrun`; nothing else to install | `gdb` 14.1 or newer: `sudo apt install gdb`, `sudo dnf install gdb`, `sudo pacman -S gdb`. Or `lldb-dap` (see below) |
| Start with | `lldb-dap :program "a.out"` | `gdb :program "a.out"` |
| Status | Tested | From docs |

**lldb-dap on Linux.** `sudo apt install lldb` (Ubuntu, Debian),
`sudo dnf install lldb` (Fedora), `sudo pacman -S lldb` (Arch). Ubuntu
names the program with its version, for example `/usr/bin/lldb-dap-18`,
and dape looks for `lldb-dap`. Link it once:

```bash
sudo ln -s /usr/bin/lldb-dap-18 /usr/local/bin/lldb-dap
```

On Ubuntu 24.04, `lldb-dap-18` can wait up to 90 s for the Ubuntu
debuginfod server at launch. If starting hangs, add
`:initCommands ["settings set plugin.symbol-locator.debuginfod.server-urls"]`
to the configuration.

**On macOS, use lldb.** gdb does not run on Apple Silicon.

---

## Rust

`cargo build` gives a debug binary in `target/debug/NAME`. Debug it with
the same adapter as C.

Without Rust's helpers the debugger shows a `Vec` or a `String` as a
type name and an address. Rust ships helpers for lldb; with them you
see `v size=3` and `s "hello"`. This config adds an `lldb-dap-rust`
configuration that loads them, offered first in Rust buffers:

```text
lldb-dap-rust :program "target/debug/NAME"
```

| | macOS | Linux |
|---|---|---|
| Adapter | Xcode's `lldb-dap`, as for C | `lldb-dap` as for C; `lldb-dap-rust` works the same. With `gdb`, Rust's helpers are not loaded |
| Status | Tested, with the helpers | From docs |

---

## Python

The adapter is the `debugpy` module, installed in the project's
virtualenv, so it debugs with the project's packages:

```bash
.venv/bin/pip install debugpy
```

Same on macOS and Linux. dape runs `python` by default, which macOS
does not have and which may not be the project's. Name the
virtualenv's interpreter in the configuration:

```text
debugpy command ".venv/bin/python" :program "main.py"
```

`debugpy` alone debugs the current file. Use `debugpy-module` to run a
package as `python -m NAME`. Status: from docs; the `command` override
was checked to reach the adapter configuration.

---

## Lua

dape has no ready-made Lua configuration. The usual adapter is
[local-lua-debugger-vscode](https://github.com/tomblind/local-lua-debugger-vscode),
a Node.js program that runs a Lua interpreter (Lua 5.1 to 5.4,
LuaJIT). It needs `node` and a build from source:

```bash
git clone https://github.com/tomblind/local-lua-debugger-vscode ~/src/local-lua-debugger-vscode
cd ~/src/local-lua-debugger-vscode && npm install && npm run build
```

Then add a configuration to `local.el`, with your clone's path:

```elisp
(with-eval-after-load 'dape
  (add-to-list 'dape-configs
               `(lua-local
                 modes (lua-ts-mode)
                 command "node"
                 command-args (,(expand-file-name "~/src/local-lua-debugger-vscode/extension/debugAdapter.js"))
                 :type "lua-local"
                 :request "launch"
                 :cwd dape-cwd
                 :extensionPath ,(expand-file-name "~/src/local-lua-debugger-vscode/")
                 :program (:lua "lua" :file dape-buffer-default)
                 :args [])))
```

Start with `lua-local` (current file) or
`lua-local :program (:lua "luajit" :file "main.lua")`.

Notes from the adapter's users: `:cwd` must be set or the adapter
crashes; the interpreter must read from stdin. Programs started by
another executable (for example `busted`) must call
`require("lldebugger").start()` themselves.

Status: from docs, **not tested here**. Lua code running inside
OpenResty or Kong (nginx workers) cannot be launched this way; it needs
a debugger that attaches to the running server.

---

## Troubleshooting

| Problem | Cause |
|---|---|
| Breakpoint never hit | Built without `-g`, optimised code, or a different path: on macOS `/tmp` is a link to `/private/tmp`, so breakpoints in files under `/tmp` do not match |
| "`lldb-dap` not found" | Not on `PATH` under that name (see Linux above) |
| "module debugpy is not installed" | `debugpy` is missing from the interpreter dape runs: pass `command ".venv/bin/python"` |
| Session starts and ends at once | The program ran to the end: no breakpoint, or `:program` points to the wrong file |

The adapter's own messages are in the buffer
`*dape-connection stderr*` and in the REPL.
