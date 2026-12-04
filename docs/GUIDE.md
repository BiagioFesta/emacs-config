# Using this Emacs

A fast, minimal Emacs 31 setup with Vim keys. One key, **SPC**, opens
every command. This page lists the keys first, then what each package
does. Other guides: [WORKFLOW.md](WORKFLOW.md) (which keys to use
together, task by task), [LANGUAGES.md](LANGUAGES.md),
[DEBUGGING.md](DEBUGGING.md) and [CODING-AGENTS.md](CODING-AGENTS.md).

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

| `SPC l` agent | | | |
|---|---|---|---|
| `l` | open the project's agent, or start one | `k` | interrupt the agent (in its buffer) |
| `n` | new agent | `m` / `M` | change model / mode |
| `w` | new agent in a new git worktree | `f` | send this file |
| `t` | show / hide the agent | `u` | usage and cost |
| `b` | switch to another agent | `p` | jump to the permission request |
| `r` | resume a past session | `y` | copy the agent's last answer |
| `F` | fork this session | `?` | all agent commands |
| `c` | write a long prompt in its own buffer | `W` / `x` | switch to / delete a worktree |

| `SPC c` code | | Vim | | | Vim |
|---|---|---|---|---|---|
| `a` | code actions (fixes) | | `x` | errors in this buffer | |
| `r` | rename symbol | | `X` | errors in the project | |
| `f` | format buffer | | `n` / `p` | next / previous error | |
| `o` | organize imports | | `l` | start the language server | |
| `d` | go to definition | `gd`; `gD` in the other window; `gp` in a window below | `q` | stop the language server | |
| `D` | find references | | `k` | documentation at point | `K` |
| `i` | find implementation | | | jump back / forward, line centred | `C-o` / `C-i` |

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
| `m` | current modes | `m` | Markdown: preview ↔ edit | | | |

`SPC h` is Emacs's full help menu (`C-h`).

---

## Editing: evil

Vim keys everywhere ([evil](https://github.com/emacs-evil/evil)), and
in special buffers like dired and help too
([evil-collection](https://github.com/emacs-evil/evil-collection)).

| Key | Does |
|---|---|
| `u` / `C-r` | undo / redo |
| `+` / `_`, or `C-d` / `C-u` | scroll half a page down / up, animated ([scroll-on-jump](https://codeberg.org/ideasman42/emacs-scroll-on-jump)); the cursor lands in the middle of the window |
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
| eglot | Language servers (LSP): completion, go to definition, rename, code actions. It starts by itself in Bash, C, C++, Go, Rust, Python, JavaScript, TypeScript and Lua, if the server is installed; elsewhere use `SPC c l` |
| flymake | Shows errors and warnings from the language server, in the fringe and with `SPC c x` |
| xref | Go to definition (`gd`, `SPC c d`; `gD` in the other window) and find references (`SPC c D`), through eglot or, without a server, a text search with ripgrep (grep if `rg` is missing) |

eglot needs the server on `PATH`, for example `clangd`, `gopls`,
`rust-analyzer`, `rass` (Python), `bash-language-server`,
`typescript-language-server`, `lua-language-server`. Without it,
opening such a file shows a one-line warning. What to install for each
language, and per-project setup: [LANGUAGES.md](LANGUAGES.md). A server stops when you close its last buffer.
Inlay hints (types shown inline as overlays) are turned off.

**Jumping.** `gd` opens a definition in this window, asking the language
server first, with the line centred; `C-o` jumps back.
`gD` opens it in the other window (split on the right if there is only
one) and keeps the caller in view: explore from there with `gd` and
`C-o`, which stay in that window. When there are several
definitions or references, pick one in the minibuffer: type to narrow,
and a preview follows after a short pause. `C-c C-e` turns the list into
an `*xref*` buffer that stays open, where `e` edits every match at once.

**Peeking.** `gp` splits your window and opens the definition in the
lower half, with the line centred, and moves you there. Your code stays
in view above.

| Key in the lower window | Does |
|---|---|
| `gd` | go deeper, in the same window |
| `C-o` / `Tab` | back / forward through the definitions you visited |
| `SPC w c` | close it and return to your code |

`gp` replaces Vim's "paste after, cursor after it": `p` then `` `] ``
pastes and puts the cursor on the last pasted character.

Formatting runs only when you ask (`SPC c f`). In files over a few MB,
typing in a tree-sitter mode slows down: each key reparses the file.

---

## Writing: Harper

[Harper](https://writewithharper.com) checks spelling and grammar in every
text buffer: commit messages, Markdown and plain text. It runs offline,
through eglot, and needs `harper-ls` on `PATH` (`brew install harper`).

A `.md` file opens as a preview (Emacs 31's `markdown-ts-view-mode`):
markup hidden, bigger headings, wrapped lines, read-only, with no Harper or
git marks; tables are drawn
with thin bars by [valign](https://github.com/casouri/valign). `i` or `SPC t m`
switches to editing (`markdown-ts-mode`); `SPC t m` goes back. Harper
starts only when you edit. New or empty files open for editing. In the
preview, `TAB` / `S-TAB` move between table cells; outside a table
`TAB` folds the heading. Line numbers count screen lines,
so `5j` lands on the line marked 5, past wrapped and hidden lines.

In a Markdown table, `TAB` / `S-TAB` move between cells. In insert state
Return goes to the next row and adds one at the end; in normal state it
scrolls, as everywhere else.

| Key | Does |
|---|---|
| (wavy underline) | a spelling or grammar problem; the message shows in the echo area |
| `SPC c a` on it | fixes: replacement words, ignore, or add to your dictionary |
| `SPC c n` / `SPC c p` | next / previous problem |
| `SPC c x` | all problems in this buffer |
| `TAB` | complete the word from the dictionary |

---

## Coding agents: agent-shell

[agent-shell](https://github.com/xenodium/agent-shell) runs Claude Code,
OpenCode, Codex and other coding agents in an Emacs buffer. `SPC l l`
offers only the agents installed on this machine; see
[CODING-AGENTS.md](CODING-AGENTS.md) for what to install. Each agent uses
its own settings and login, as in a terminal.

Starting in a project with past sessions asks whether to resume one or
start fresh. Proposed edits open as a diff to accept or reject. The header
shows how full the context is and the session's cost; a summary follows
each turn. No transcripts are saved: each agent keeps its own history.
agent-shell's files, worktrees included, go under `var/agent-shell/`,
never into the project.

### Getting around

An agent buffer opens in **insert state**, on the prompt. There `SPC` types
a space: the leader is **`M-SPC`**, or press `ESC` first. Vim-style keys
come from [evil-collection](https://github.com/emacs-evil/evil-collection)'s
agent-shell module, plus a few fixes in this config.

**Between your code and the agent**

| Key | Does |
|---|---|
| `SPC l l` | go to the project's agent in the other window, or a new one on the right (starts an agent if none); a selected region or the error at point goes into its prompt |
| `SPC l t` | show / hide the agent; hiding gives the window back |
| `C-^` | back to the last buffer (your code) |
| `SPC w w` / `SPC w h` `SPC w l` | move between the two windows |
| `SPC l b` | switch to another agent (another project or task) |
| `SPC TAB TAB` | switch task: each `SPC l w` worktree has its own workspace |

**Writing and sending**

| Key | State | Does |
|---|---|---|
| `RET` | insert | new line in the prompt |
| `RET` | normal | send; while the agent works, the prompt is queued |
| `RET` on a link or heading | any | open the link / fold the heading, never send |
| `M-RET` | any | steer: send into the running turn (Claude Code, Codex) |
| `C-c C-c`, or `gx` | any / normal | interrupt the agent (asks first) |
| `SPC l c`, `gc` or `C-c C-o` | | write a long prompt in a compose buffer (opens in insert) |
| `C-c C-c`, or `ZZ` / `:w` | compose | send it; `C-c C-k` or `ZQ` / `:q` cancels |
| `M-p` / `M-n` (`M-k` / `M-j` in normal) | compose | older / newer prompts |
| `gv` / `gm`, or `C-c C-v` / `C-c C-m` | normal / any | change model / mode; `C-<tab>` or `gs` cycles the mode |
| `gF` / `gr` / `gR` | normal | fork / reload / restart the session |

**Moving through the conversation** (normal state)

| Key | Does |
|---|---|
| `[[` / `]]` | previous / next block: your prompt, answer, thought, tool call, usage |
| `gk` / `gj` or `S-TAB` / `TAB` | previous / next item, buttons and links included |
| `{` / `}` | previous / next paragraph |
| `RET` on a heading or link | fold / unfold it, open the link; `C-u RET` folds the whole activity group |
| `C-M-u` | up to the start of the item you are in |
| `G` | the end: the live prompt |
| `SPC s s` | search the conversation (consult-line) |
| `SPC l y` | copy the agent's last answer |

**Answering the agent**

| Key | Does |
|---|---|
| `y` / `n` / `!` / `v` | normal state, while a request waits: allow once / reject / always allow / view the diff |
| `SPC l p` | jump to the latest permission request |
| its letter, or `RET` | on the request's buttons (shown on each) |
| `gy` / `gn` / `q` / `gf` | in a diff: accept all / reject all / close / open the file |

With no request waiting, `y` and `n` are Vim's yank and search-next.

**The viewport** (`C-c C-o` or `go` in the agent with the cursor above the
prompt; on the prompt it opens the compose buffer) shows one exchange at a
time, in normal state:

| Key | Does |
|---|---|
| `]]` / `[[` | next / previous exchange |
| `gj` / `gk` or `TAB` / `S-TAB` | next / previous item |
| `gr` / `gy` | reply / answer yes |
| `g1` … `g9` | pick an option the agent offered |
| `go` | back to the agent |
| `RET`, `ZZ` | interrupt the agent |
| `q` | hide the viewport |
| `g?` | all viewport keys |

**Closing**

| Key | Does |
|---|---|
| `SPC l t` | hide the agent (it keeps working) |
| `SPC b k` | kill it: the session ends, `SPC l r` resumes it later |
| `SPC TAB k` | close a task's workspace; then `SPC l x` deletes its worktree |

---

## Debugging: dape

[dape](https://github.com/svaante/dape) talks to debuggers through the
Debug Adapter Protocol. `SPC d d` asks which configuration to run, for
example `lldb-dap :program "target/debug/app"`; `TAB` completes the names.
Info buffers (locals, stack, breakpoints) open on the left, the REPL at
the bottom, and values appear next to the code while stopped.

| Language | Debugger |
|---|---|
| C, C++, Rust | `lldb-dap` (`lldb-dap-rust` for Rust shows `Vec` and `String` contents): from Xcode on macOS (found by itself); on Linux `gdb` 14.1 or newer for C and C++, or your distribution's lldb. Build with debug info (`-g`, `cargo build`) |
| Python | `debugpy` in the project's virtualenv (`pip install debugpy`) |

Install steps for macOS and Linux, Rust and Lua setups, and
troubleshooting: [DEBUGGING.md](DEBUGGING.md).

---

## Git: magit, forge and diff-hl

| Package | What it does |
|---|---|
| [magit](https://magit.vc) | Git from Emacs: `SPC g g` opens the status of the project |
| [forge](https://magit.vc/manual/forge/) | GitHub pull requests and issues inside magit: list, read, comment, create, check out |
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

**forge.** The status buffer lists the repository's open pull requests
and issues, read from a local copy. Inside magit:

| Key | Does |
|---|---|
| `@` | forge menu: fetch, list, create a pull request or issue, check out a PR |
| `@ f f` | fetch pull requests and issues from GitHub (first time: adds the repo) |
| `RET` on a PR or issue | read it; `C-c C-n` comment, `C-c C-c` to send |
| `C-c C-o` | open the thing at point on GitHub |

forge signs in through the [GitHub CLI](https://cli.github.com), `gh`:
it asks `gh` for its token when needed and keeps it only in memory, so
there is no separate token to create or renew. Once per machine, install
`gh` (`brew install gh`, or your distribution's package), then:

```bash
gh auth login
```

```bash
gh auth refresh -s user
```

```bash
git config --global github.user YOUR-USER
```

forge's documentation asks for the `user` scope, which `gh` does not
include by default; the second command adds it.

---

## Windows and workspaces

| Feature | What it does |
|---|---|
| [popper](https://github.com/karthink/popper) | Help, compile, grep, xref and terminal buffers open as popups at the bottom, without taking the focus. The compile popup follows the output as it runs, and stops at the first error. `q` closes a popup and kills its buffer; `` C-` `` or `` SPC w ` `` only hides it, so the same key brings it back. `` M-` `` / `SPC w ~` cycles popups; `` C-M-` `` / `SPC w !` turns a popup into a normal window and back. Popups are kept per workspace |
| [vterm](https://github.com/akermu/emacs-libvterm) | A real terminal: `SPC o t` opens the project's own, at its root, as a popup. Its first start compiles a module (needs `cmake`, `libtool` and `libvterm`: `brew install cmake libtool libvterm` on macOS, `libvterm-dev` on Debian/Ubuntu) |
| Splits | A new split opens below or to the right and takes the focus; all windows in the row resize evenly |
| winner | Undo window layout changes: `SPC w u` |
| [ace-window](https://github.com/abo-abo/ace-window) | `SPC w w` (or `M-o`) moves to another window: with two it switches at once, with more each window shows a home-row letter (`a s d f`…) to press. Before the letter, `x` closes a window, `m` swaps it, `?` lists more |
| [perspective](https://github.com/nex3/perspective-el) | Workspaces, each with its own buffers (`SPC TAB`). `SPC ,` only lists the current workspace's buffers |
| Layout keys | Reshape all windows at once, keeping their buffers: `SPC w X` transpose (side by side ↔ stacked), `SPC w ]` / `SPC w [` rotate the layout 90° clockwise / anticlockwise, `SPC w F` / `SPC w V` flip left-right / top-down. Also on `C-x w t`, `C-x w r`, `C-x w f` (Emacs 31). Popups stay where they are |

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
| Quit | Closing Emacs asks first; type `yes` in full |
| No clutter | No backup, auto-save or lock files |
| macOS dired | Folder listings are computed in Emacs, without `ls` |

---

## For developers

| Command | Does |
|---|---|
| `make check` | Byte-compile everything; any warning fails |
| `make test-channels` | Install and start the config on both package channels |
| `make bench` | Startup, file-open, scroll and long-line benchmarks |

Rules for changes: [AGENTS.md](../AGENTS.md). Decisions and their
measurements: [docs/adr/](adr/).
