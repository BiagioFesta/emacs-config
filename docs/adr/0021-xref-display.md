# 21. Where cross-references appear

Date: 2026-11-28

## Status

Accepted

## Context

xref (built in) finds definitions and references, through eglot or a
text search. With Emacs defaults, several results open an `*xref*`
buffer, which popper shows as a bottom popup (ADR 0011). A single
definition opens in the current window, even when its file is already
visible in another window.

Emacs 31 makes xref jumps go through `display-buffer` with the category
`xref-jump`, so `display-buffer-alist` can choose the window. It also
adds `e` in `*xref*` buffers to edit every match.

consult provides `consult-xref`. It shows several results in the
minibuffer, with narrowing and a live preview that this config already
debounces (0.4 s). Doom uses it with vertico. embark-consult exports its
list to a normal `*xref*` buffer (`C-c C-e`), so the editable list stays
one key away.

Without a language server, references and `project-find-regexp` search
with `grep`. ripgrep is faster on large trees and skips ignored files.
It is not installed everywhere.

A common flow is to explore a function while keeping its caller in
view, to remember which arguments it passes. VS Code ("Open Definition
to the Side"), Vim (`C-w ]`) and Neovim pickers (jump to a split) open
the definition next to the caller. Emacs has
`xref-find-definitions-other-window` (`C-x 4 .`), a chord.

A first version of this layer routed `xref-jump` to a window already
showing the file. With a definition window next to the caller, that
rule broke the flow: exploring back into the caller's file moved the
caller window (tested in batch Emacs).

Tested in batch Emacs, with the caller in `a.el`: `gD` opened `b.el` on
the right; `gd` deeper and `C-o` back stayed in that window; `gd` to a
function in `a.el` also stayed there, and the caller did not move.
Several references went to `consult-xref`, found with ripgrep.

## Decision

- Show several definitions or references with `consult-xref`.
- `gd` jumps in the current window (Emacs and Vim default); no
  `display-buffer-alist` rule for `xref-jump`.
- `gD` opens the definition in the other window, splitting when there is
  one window. Plain keys, no chord. It replaces Vim's rarely used "go to
  global declaration".
- Use ripgrep for xref searches when `rg` is on `PATH`, checked when xref
  loads.

## Consequences

The caller stays where it is while you explore in the other window.
`gD` from the definition window goes back to the caller's window, so
the habit is `gD` once, then `gd` inside. Picking a reference closes the
list; to keep it, export it with `C-c C-e`. The popup rule for `*xref*`
buffers still covers exported lists. Nothing runs at startup, and there
is no recurring cost.
