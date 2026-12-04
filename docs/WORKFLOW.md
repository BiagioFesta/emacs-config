# Workflow

How I work in this Emacs, task by task. [GUIDE.md](GUIDE.md) lists every
key; this page says which keys to use together, and when.

The page is personal and grows over time. Each flow has a status:

- **in use**: how I do it today;
- **suggested**: a good starting point, from this config and from common
  practice (Vim, Doom, Prot, VS Code), not yet tried for real.

When a flow changes, update it here in the same commit (see
[AGENTS.md](../AGENTS.md)).

Three habits run through every flow:

- **Plain keys first.** `SPC` and evil keys, not Ctrl or Meta chords.
- **Jump, then come back.** Every jump goes on a jump list; `C-o` returns
  and `C-i` goes forward again, with the line centred.
- **Search, don't browse.** Type a few words in any order (orderless)
  rather than walking folders or lists.

---

## Start the day

*Status: suggested*

| Step | Keys |
|---|---|
| Open a project | `SPC p p`, pick it, then pick a file |
| One workspace per project | `SPC TAB TAB`, name it after the project |
| Back to yesterday's files | `SPC f r` (recent files) |
| Check the repository | `SPC g g` |

Why: a workspace keeps each project's buffers apart, so `SPC ,` shows only
what belongs to the task at hand (Doom and Spacemacs work the same way).

## Find a file or buffer

*Status: suggested*

| Need | Keys |
|---|---|
| A file in this project | `SPC SPC`, type parts of the path: `plug hand` |
| A file anywhere | `SPC .`, `TAB` expands `~/.e/i` |
| An open buffer | `SPC ,` |
| The buffer I was just in | `C-^` or `SPC b p` |
| The folder of this project | `SPC p d` |

Tip: to toggle between two files, `C-^` beats any list.

## Read code and follow a call

*Status: in use*

Reading a function and wanting to see what it calls:

| Situation | Keys |
|---|---|
| Just go there | `gd`, read, `C-o` back |
| Keep the caller in view, side by side | `gD`; explore with `gd` / `C-o` in that window |
| Quick look below, then close | `gp`; `gd` deeper, `C-o` back, `SPC w c` close |
| Who calls this? | `SPC c D`, pick one, `C-o` back |
| Implementations of an interface | `SPC c i` |
| Documentation of the symbol | `SPC c k` (or `K`) |
| Functions in this file | `SPC s i` |

Example: reading `handler.lua`, I see `validate(conf)`.
`gp` opens `validate` below. Inside it calls `schema.check`: `gd` goes
there, still below. `C-o` `C-o` brings me back to `validate`, `SPC w c`
closes the window, and my cursor is where it was.

Rule of thumb: `gd` when I will not need the caller again, `gp` when I
will, `gD` when I need both for a long time.

## Search

*Status: suggested*

| Need | Keys |
|---|---|
| A word in this buffer | `/word`, `n` / `N`; or `SPC s s` for a list with preview |
| The word under the cursor | `*` / `#` |
| Text in the whole project | `SPC s p` |
| Narrow the results to one folder | in `SPC s p`, type `#text -- -g *.lua` |
| Keep the results open | `C-c C-e` in the list |

## Rename or change many places

*Status: suggested*

| Scope | Keys |
|---|---|
| A symbol, with a language server | `SPC c r` |
| Text across files | `SPC s p`, `C-c C-e`, `i`, `:%s/old/new/g`, `C-c C-c`, `:wa` |
| Lines in this buffer | `:%s/old/new/gc` |
| A quick fix the server offers | `SPC c a` |

Prefer `SPC c r` when a server runs: it knows scopes, text search does not.

## Move around a file

*Status: suggested*

| Need | Keys |
|---|---|
| Skim through the file | `+` / `_` (half a page down / up) |
| A line I can see | relative number, then `5j` / `12k` |
| A spot I can see | `s` and two characters, then the label |
| Back where I was | `C-o` |
| Select the thing around the cursor | `v`, then `v` again to grow, `V` to shrink |
| Fold noise away | `za`, or `zm` / `zr` for all |

## Work with windows

*Status: suggested*

| Need | Keys |
|---|---|
| Split right / below | `SPC w v` / `SPC w s` |
| Move between windows | `SPC w w`; with 3 or more, then the letter on the window |
| Close this / all others | `SPC w c` / `SPC w o` |
| Undo a layout mess | `SPC w u` (repeat to go further back) |
| Side by side ↔ stacked | `SPC w X` |
| Swap the two halves | `SPC w F` |
| Hide / bring back the popup | `` SPC w ` `` |

Tip: keep two windows at most while coding; a third usually means a popup
(help, compile, terminal) that `` SPC w ` `` can hide.

## Errors and warnings

*Status: suggested*

| Need | Keys |
|---|---|
| Next / previous problem | `SPC c n` / `SPC c p` |
| All in this buffer / project | `SPC c x` / `SPC c X` |
| Fix it | `SPC c a` on it |
| Format the file | `SPC c f` |

## Build, test, run

*Status: suggested*

| Need | Keys |
|---|---|
| Compile or run tests | `SPC p c`, edit the command once, `RET` |
| Jump to an error in the output | `RET` on it |
| Give a project its own command | `compile-command` in its `.dir-locals.el` ([LANGUAGES.md](LANGUAGES.md)) |
| A terminal at the project root | `SPC o t`, `` SPC w ` `` to hide it |
| A second terminal here | `SPC o T` |

## Debug

*Status: suggested*

`SPC d b` on a line, `SPC d d` to start, then `SPC d n`, and `n` `n` `s`
`o` `c` without the leader. `SPC d x` evaluates an expression, `SPC d q`
quits. Setup per language: [DEBUGGING.md](DEBUGGING.md).

## Git

*Status: suggested*

| Need | Keys |
|---|---|
| What changed in this file | fringe marks; `SPC g n` / `SPC g p` |
| Undo one change | `SPC g r` on it |
| Stage and commit | `SPC g g`, `s`, `c c`, write, `C-c C-c` |
| Who wrote this line | `SPC g b` |
| History of this file | `SPC g l` |
| Review a pull request | `SPC g g`, `@ f f`, `RET` on the PR |

## Work with a coding agent

*Status: suggested*

| Need | Keys |
|---|---|
| Ask the project's agent, code still in view | `SPC l l`, type, `ESC`, `RET` |
| Change a piece of code | `v` (again to grow), `SPC l l`, say what to change, `ESC` `RET`; `y` on the diff |
| Fix the error under the cursor | `SPC l l`: the error is in the prompt; "fix this", `ESC` `RET` |
| Send the file I am in | `SPC l f` |
| A long prompt | `SPC l c`, write, `ZZ` |
| Answer a permission request | `y` / `n` / `v` |
| A task apart from this one | `SPC l w`: new worktree and workspace |
| Back to my code | `SPC l t` |

## Several tasks at once

*Status: suggested*

One workspace per task (`SPC TAB TAB`), one worktree per agent task
(`SPC l w`). Switch with `SPC TAB n` / `p`. When a task is done:
`SPC TAB k`, then `SPC l x` to delete its worktree.

## Read and write Markdown

*Status: suggested*

| Need | Keys |
|---|---|
| Read a `.md` file | open it: it shows as a preview, markup hidden |
| Edit it | `i` to type where the cursor is, or `SPC t m`; `SPC t m` again for the preview |
| A new file | `SPC .` and a name: empty files open for editing |

## Learn as I go

*Status: suggested*

| Need | Keys |
|---|---|
| What comes after a prefix | press `SPC` and wait |
| What does this key do? | `SPC h k` |
| Find a command by name | `SPC :` |
| Actions on the thing under the cursor | `SPC a` (embark), `C-;` in the minibuffer |

---

## To explore

Ideas not yet tried, to move into a section once settled:

- A one-key close for the `gp` window (`q`).
- Bookmarks (`m` / `` ` ``) for spots I return to often.
- Registers for saved window layouts.
