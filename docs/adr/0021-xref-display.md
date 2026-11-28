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

Tested in batch Emacs:
- `gd` went to the window already showing the definition's file, and
  stayed in the current window when the file was not visible;
- a single definition jumped directly;
- several references went to `consult-xref`, found with ripgrep.

## Decision

- Show several definitions or references with `consult-xref`.
- Route `xref-jump` to `display-buffer-reuse-window`, then
  `display-buffer-same-window`.
- Use ripgrep for xref searches when `rg` is on `PATH`, checked when xref
  loads.

## Consequences

Picking a reference closes the list. To keep it, export it with
`C-c C-e`. The popup rule for `*xref*` buffers still covers exported
lists. Nothing runs at startup, and there is no recurring cost.
