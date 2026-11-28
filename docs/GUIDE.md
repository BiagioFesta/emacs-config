# Using this Emacs

A fast, minimal Emacs 31 setup with Vim keys. One key, **SPC**, opens
every command. This page is the whole manual: keys first, then what
each package does.

---

## Start

| Step | How |
|---|---|
| Requirements | Emacs 31.1+. On macOS: `brew install --cask emacs-app` |
| Try the config | `make run` (GUI) or `make tty` (terminal), without touching `~/.emacs.d` |
| First start | Packages install by themselves. MELPA packages show a diff to review: accept it |
| Per-machine settings | `local-preload.el` (before modules) and `local.el` (after), both git-ignored |

Options for `local-preload.el`:

| Option | Values | Default |
|---|---|---|
| `bf-config-package-channel` | `edge` (newest code, MELPA first) · `stable` (releases first) | `edge` |
| `bf-config-ui-font` | a font such as `"JetBrains Mono-14"`; `""` keeps the Emacs default | `""` |

Both files must start with `;;; -*- lexical-binding: t; -*-`.

---

## The leader: SPC

Press **SPC** in normal, visual or motion state, **M-SPC** (Option-Space)
in insert state. Wait a moment and a menu (which-key) shows what comes
next.

The **Vim** columns show the standard Vim key for the same action, so
you can learn Vim as you go. Each one also works here, through evil.

| Key | Does | Vim |
|---|---|---|
| `SPC SPC` | Find a file in the current project | |
| `SPC .` | Find a file | `:e file` |
| `SPC ,` | Switch buffer | `:b name` |
| `SPC :` | Run a command (`M-x`) | |
| `SPC u` | Universal argument (`C-u` scrolls in evil) | |
| `SPC a` | Actions on the thing at point (embark) | |
| `SPC A` | Default action on the thing at point | |

| `SPC f` file | | Vim | `SPC b` buffer | | Vim |
|---|---|---|---|---|---|
| `f` | find file | `:e` | `b` | switch buffer | `:b` |
| `r` | recent files | | `k` | kill buffer | `:bd` |
| `s` | save | `:w` | `i` | buffer list (ibuffer) | `:ls` |
| `S` | save as | `:sav` | `r` | reload from disk | `:e!` |
| `R` | rename file | | `n` / `p` | next / previous buffer | `:bn` / `:bp` |
| | | | | last buffer | `C-^` |

| `SPC p` project | | Vim | `SPC s` search | | Vim |
|---|---|---|---|---|---|
| `p` | switch project | | `s` | lines in this buffer | `/` `?` |
| `f` | find file | | `p` | text in project (ripgrep) | `:grep` |
| `b` | project buffers | | `i` | jump to a definition (imenu) | |
| `s` | search (ripgrep) | `:grep` | `u` | undo history (vundo) | |
| `d` | project folder (dired) | | | word under cursor | `*` `#` |
| `c` | compile | `:make` | | | |
| `k` | kill project buffers | | | | |

| `SPC c` code | | Vim | | | Vim |
|---|---|---|---|---|---|
| `a` | code actions (fixes) | | `x` | errors in this buffer | |
| `r` | rename symbol | | `X` | errors in the project | |
| `f` | format buffer | | `n` / `p` | next / previous error | |
| `o` | organize imports | | `l` | start the language server | |
| `d` | go to definition | `gd` | `q` | stop the language server | |
| `D` | find references | | | documentation at point | `K` |
| `i` | find implementation | | | jump back / forward | `C-o` / `C-i` |

| `SPC d` debug | | | |
|---|---|---|---|
| `d` | start a debug session | `n` | next line (step over) |
| `b` | toggle breakpoint | `s` / `o` | step in / out |
| `B` | remove all breakpoints | `c` | continue |
| `l` / `e` | log / conditional breakpoint | `u` | run to cursor |
| `x` | evaluate an expression | `r` / `p` | restart / pause |
| `w` | watch | `q` | quit the session |
| `i` / `R` | info buffers / REPL | | |

After any `SPC d` step, `n`, `s`, `o`, `c` repeat without the leader
(repeat-mode); any other key ends that.

| `SPC g` git | | | |
|---|---|---|---|
| `g` | status (magit) | `n` / `p` | next / previous change |
| `d` | all git commands | `r` | undo this change |
| `f` | commands for this file | `s` | stage this change |
| `b` | blame | | |
| `l` | log of this file | | |

| `SPC w` window | | Vim | `SPC TAB` workspace | |
|---|---|---|---|---|
| `h` `j` `k` `l` | move left/down/up/right | `C-w h` … `C-w l` | `TAB` | switch or create |
| `w` / `p` | next / last window | `C-w w` / `C-w p` | `n` / `p` | next / previous |
| `s` / `v` | split below / right | `C-w s` / `C-w v` | `r` | rename |
| `c` / `o` | close this / close others | `C-w c` / `C-w o` | `a` | add buffer |
| `=` | equal sizes | `C-w =` | `k` | kill workspace |
| `a` | jump to window by letter | | | |
| `u` / `U` | undo / redo layout | | | |
| `` ` `` | hide / show the last popup | | | |
| `~` | next popup | | | |
| `!` | popup ↔ normal window | | | |

`SPC w` is evil's `C-w` map: every Vim `C-w` key works after `SPC w` too.

| `SPC o` open | |
|---|---|
| `t` | terminal of this project (at its root) |
| `T` | new terminal in this folder |

| `SPC h` help | | `SPC t` toggle | | `SPC q` quit | | Vim |
|---|---|---|---|---|---|---|
| `f` | function | `l` | line numbers | `q` | quit Emacs | `:qa` |
| `v` | variable | `h` | current-line highlight | `r` | restart Emacs | |
| `k` | key | `w` | line wrap | | | |
| `m` | current modes | | | | | |

`SPC h` is Emacs's full help menu (`C-h`).

---

## Editing: evil

Vim keys everywhere ([evil](https://github.com/emacs-evil/evil)), and
in special buffers like dired and help too
([evil-collection](https://github.com/emacs-evil/evil-collection)).

| Key | Does |
|---|---|
| `u` / `C-r` | undo / redo |
| `C-u` / `C-d` | scroll up / down half a page |
| `Y` | copy to end of line |
| `5j`, `12k` | jump using the relative line numbers |
| `SPC s u` | undo history as a tree (vundo) |
| `s` | jump: type a few characters, pause, then press the label shown on the target ([avy](https://github.com/abo-abo/avy)). Works after an operator: `d s` deletes up to and including the target. `cl` does what Vim's `s` did |
| `v` in visual | grow the selection: word → expression → statement → block → function (expreg) |
| `V` in visual | shrink it back one step (`V` in normal state is still line selection) |
| `za` / `zc` / `zo` | toggle / close / open the fold at point |
| `zm` / `zr` | close / open all folds (slow in files over a few hundred KB) |

**vundo** shows the undo history as a tree:

| Key | Does | Key | Does |
|---|---|---|---|
| `f` / `b` | forward / back in time | `a` / `e` | start / end of branch |
| `n` / `p` | next / previous branch | `d` | diff with the current state |
| `RET` | keep this state | `q` | quit |

---

## Finding things: vertico, orderless, marginalia, consult

| Package | What it does |
|---|---|
| [vertico](https://github.com/minad/vertico) | Shows candidates as a vertical list |
| [orderless](https://github.com/oantolin/orderless) | Type words in any order: `plugin handler` matches `kong/plugins/x/handler.lua` |
| [marginalia](https://github.com/minad/marginalia) | Notes next to candidates: command docs, file sizes |
| [consult](https://github.com/minad/consult) | Search and switch commands, with live preview |

In the list:

| Key | Does |
|---|---|
| `C-n` / `C-p` or arrows | next / previous candidate |
| `RET` | choose |
| `TAB` | copy the candidate into the input |
| `M-RET` | use exactly what you typed |
| `M-n` / `M-p` | input history |

File names use prefix matching: `~/.e/i` then `TAB` expands paths.
Previews of files (recent files, grep, bookmarks) wait for a short pause.

### While typing: corfu and cape

| Package | What it does |
|---|---|
| [corfu](https://github.com/minad/corfu) | A popup of candidates appears after 3 letters and a short pause, with the documentation of the selected one beside it. Candidates you picked before come first |
| [cape](https://github.com/minad/cape) | Adds file paths, language keywords and words from open buffers of the same mode to what the mode (eglot, Emacs Lisp) offers |

| Key | Does |
|---|---|
| `TAB` | Indent; if already indented, complete |
| `C-n` / `C-p` or `C-j` / `C-k` | next / previous candidate |
| `RET` | insert the candidate |
| `ESC` | close the popup and go to normal state |
| `C-SPC` | add a separator, to match several words in any order (orderless) |

In text buffers the popup does not open by itself: press `TAB` to
complete, with dictionary words first.

### Templates: tempel

[tempel](https://github.com/minad/tempel) inserts templates with fields to
fill. Type `<` and the start of a name, for example `<tod`, and pick it
from the popup. Your own templates are in `templates.eld`;
[tempel-collection](https://github.com/Crandel/tempel-collection) adds
common ones per language. Language servers' completions that insert
arguments (`add(int a, int b)`) use the same fields
([eglot-tempel](https://github.com/fejfighter/eglot-tempel)).

| Key | Does |
|---|---|
| `<name` | offer templates in the popup |
| `SPC i s` | pick a template from a list |
| `TAB` / `S-TAB` | next / previous field while filling a template |
| `M-RET` | finish the template |

### Acting on things: embark

[embark](https://github.com/oantolin/embark) opens a menu of actions for
the candidate under the cursor in the minibuffer, or for the thing at
point in a buffer (a file name, a URL, a symbol, a region).

| Key | Does |
|---|---|
| `C-;` (or `SPC a` in a buffer) | action menu: press the action's key, or `C-h` to search them |
| `C-M-;` (or `SPC A`) | run the default action at once |
| `C-c C-e` in the minibuffer | export the whole list to a buffer |

Export turns a list into the buffer that fits it: files into dired, buffers
into ibuffer, `consult-ripgrep` matches into a grep buffer, `consult-line`
matches into occur.

**Change many files at once:**

1. `SPC s p`: search the project, for example `old_name`.
2. `C-c C-e`: export the matches to a grep buffer.
3. `i`: edit the results (Emacs 31's `grep-edit-mode`). Use any evil
   command, for example `:%s/old_name/new_name/g`.
4. `C-c C-c`: finish. The files are changed in their buffers.
5. `:wa` or `SPC f s` in each buffer: save them.

The same works for `consult-line` (`SPC s s`): export with `C-c C-e`,
then `i` in the occur buffer, and `C-c C-c` to finish.

Standard Emacs keys also use consult:

| Key | Does |
|---|---|
| `C-x b` | switch buffer, with preview |
| `C-x p b` | switch buffer in project |
| `M-y` | paste from the kill ring |
| `M-g g` / `M-g i` | go to line / jump to definition |
| `M-s l` / `M-s r` | search lines / search project |

---

## Programming: tree-sitter, eglot, flymake

| Feature | What it does |
|---|---|
| Tree-sitter | Every language uses its tree-sitter mode: faster highlighting and indentation. The first time you open a language, Emacs asks to install its grammar (it needs git and a C compiler); grammars go to `var/tree-sitter/` |
| eglot | Language servers (LSP): completion, go to definition, rename, code actions. It starts by itself in C, C++, Go, Rust, Python, JavaScript, TypeScript and Lua, if the server is installed; elsewhere use `SPC c l` |
| flymake | Shows errors and warnings from the language server, in the fringe and with `SPC c x` |

eglot needs the server on `PATH`, for example `clangd`, `gopls`,
`rust-analyzer`, `pyright`, `typescript-language-server`,
`lua-language-server`. Without it, opening such a file shows a
one-line warning. A server stops when you close its last buffer.
Inlay hints (types shown inline as overlays) are turned off.

Formatting runs only when you ask (`SPC c f`). In files over a few MB,
typing in a tree-sitter mode slows down: each key reparses the file.

---

## Writing: Harper

[Harper](https://writewithharper.com) checks spelling and grammar in every
text buffer: commit messages, Markdown (`.md` opens in Emacs 31's
`markdown-ts-mode`) and plain text. It runs offline, through eglot, and
needs `harper-ls` on `PATH` (`brew install harper`).

| Key | Does |
|---|---|
| (wavy underline) | a spelling or grammar problem; the message shows in the echo area |
| `SPC c a` on it | fixes: replacement words, ignore, or add to your dictionary |
| `SPC c n` / `SPC c p` | next / previous problem |
| `SPC c x` | all problems in this buffer |
| `TAB` | complete the word from the dictionary |

---

## Debugging: dape

[dape](https://github.com/svaante/dape) talks to debuggers through the
Debug Adapter Protocol. `SPC d d` asks which configuration to run, for
example `lldb-dap :program "target/debug/app"`; `TAB` completes the names.
Info buffers (locals, stack, breakpoints) open on the left, the REPL at
the bottom, and values appear next to the code while stopped.

| Language | Debugger |
|---|---|
| C, C++, Rust | `lldb-dap` (`lldb-dap-rust` for Rust shows `Vec` and `String` contents): from Xcode on macOS (found by itself), `brew install llvm` or your distribution's lldb on Linux. Build with debug info (`-g`, `cargo build`) |
| Go | `dlv` (`brew install delve`) |
| Python | `debugpy` in the project's virtualenv (`pip install debugpy`) |

Install steps for macOS and Linux, Rust and Lua setups, and
troubleshooting: [DEBUGGING.md](DEBUGGING.md).

---

## Git: magit and diff-hl

| Package | What it does |
|---|---|
| [magit](https://magit.vc) | Git from Emacs: `SPC g g` opens the status of the project |
| [diff-hl](https://github.com/dgutov/diff-hl) | Marks added, changed and deleted lines in the fringe, and git status in dired |

In the magit status buffer (Vim keys from evil-collection):

| Key | Does | Key | Does |
|---|---|---|---|
| `s` / `u` | stage / unstage | `c c` | commit (`C-c C-c` to finish) |
| `TAB` | show / hide a section | `P p` | push |
| `RET` | open the file at that line | `F p` | pull |
| `x` | discard | `b b` | switch branch |
| `?` | every command | `q` | close |

Markers update when you save and after magit commands.

---

## Windows and workspaces

| Feature | What it does |
|---|---|
| [popper](https://github.com/karthink/popper) | Help, compile, grep, xref and terminal buffers open as popups at the bottom, without taking the focus. `q` closes a popup and kills its buffer; `` C-` `` or `` SPC w ` `` only hides it, so the same key brings it back. `` M-` `` / `SPC w ~` cycles popups; `` C-M-` `` / `SPC w !` turns a popup into a normal window and back. Popups are kept per workspace |
| [vterm](https://github.com/akermu/emacs-libvterm) | A real terminal: `SPC o t` opens the project's own, at its root, as a popup. Its first start compiles a module (needs `cmake`, `libtool` and `libvterm`: `brew install cmake libtool libvterm` on macOS, `libvterm-dev` on Debian/Ubuntu) |
| Balanced splits | A new split resizes all windows in the row evenly |
| winner | Undo window layout changes: `SPC w u` |
| [ace-window](https://github.com/abo-abo/ace-window) | `M-o` or `SPC w a`, then a letter, jumps to that window |
| [perspective](https://github.com/nex3/perspective-el) | Workspaces, each with its own buffers (`SPC TAB`). `SPC ,` only lists the current workspace's buffers |
| Layout keys | `C-x w r` rotate, `C-x w f` flip, `C-x w t` transpose (Emacs 31) |

perspective also has its own prefix, `C-c M-p`.

---

## Built in, already set up

| Feature | What you get |
|---|---|
| Theme | modus-vivendi-tinted: dark, high contrast |
| Line numbers | Relative, in code and text, with the current line highlighted. The highlight hides while a visual selection is shown |
| Mode line | Minor modes folded into ` …` |
| History | Minibuffer history, cursor position per file and recent files survive restarts |
| Auto-revert | Buffers follow changes on disk (git checkout, formatters) |
| Long lines | Very long lines (minified files) stay fast (`so-long`) |
| editorconfig | Follows `.editorconfig` files |
| Typing | Typing replaces the selection; `y`/`n` instead of `yes`/`no` |
| No clutter | No backup, auto-save or lock files |
| macOS dired | Folder listings are computed in Emacs, without `ls` |

---

## For developers

| Command | Does |
|---|---|
| `make check` | Byte-compile everything; any warning fails |
| `make test-channels` | Install and start the config on both package channels |
| `make bench` | Startup, file-open and scroll benchmarks |

Rules for changes: [AGENTS.md](../AGENTS.md). Decisions and their
measurements: [docs/adr/](adr/).
