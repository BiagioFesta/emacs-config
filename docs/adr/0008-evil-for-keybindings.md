# 8. Evil for keybindings

Date: 2026-11-28

## Status

Accepted. `C-u` now runs the animated scroll of [ADR 24](0024-smooth-half-page-scroll.md).

## Context

The user wants Vim-style editing, with relative line numbers for counted
jumps. Evil is the standard Vim layer for Emacs; evil-collection adds
Vim keys to special buffers (dired, help, magit, ...).

Measured on the reference machine:

- Startup: evil and evil-collection add about 100 ms (terminal: 0.12 s
  without, 0.22 s with). Most of it is loading evil's libraries.
  `evil-collection-init` adds about 50 ms of that, because it loads its
  modules for features already loaded at startup.
- Moving 300 lines with `j` is faster than with `C-n` (1.19 s against
  1.60 s in a 3.5 MB C file), because `j` moves by logical line.

The NonGNU ELPA release of evil, 1.15.0, is from March 2024. It is older
than Emacs 30 and 31 and gives compile warnings there (obsolete
`defadvice`, missing `lexical-binding`). Development is active.

## Decision

- Use evil with `evil-collection-init` for all modes.
- Install evil from MELPA, pinned through `package-pinned-packages`, so
  its upgrades go through the MELPA diff review, on either package
  channel. evil-collection follows the channel: its NonGNU release
  (September 2026) is recent enough for `stable`.
- Use the built-in `undo-redo` as undo system.
- Use SPC as leader key, through its own intercept keymap
  (`bf-config-leader-mode`) and the built-in which-key; no general.el (no release since June 2025).
- `C-u` scrolls up and `Y` yanks to the end of the line; the universal
  argument moves to `SPC u`.

## Consequences

Startup is about 100 ms slower. Each evil upgrade asks for a review.
The pin should be removed when NonGNU ELPA ships a newer evil release.
Do not use use-package's `:pin`: it runs `package-initialize` at every
startup.
