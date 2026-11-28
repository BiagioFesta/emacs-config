# 16. Avy on s for jumps

Date: 2026-11-28

## Status

Accepted

## Context

Jumping to visible text by typing a few characters and a label is common
in Vim setups (vim-sneak, leap, flash.nvim). The Emacs options:

- avy: mature, GNU ELPA 0.5.0, MELPA build from November 2024. Already
  installed as a dependency of ace-window. Evil defines its jumps as
  motions (`evil-avy-goto-char-timer`), so they work with operators.
- flash: a flash.nvim port with labels during search, remote actions
  and tree-sitter selection. MELPA only, young (52 commits).
- evil-snipe: two-character `s`/`S` motions without labels, Doom's
  default; last update in May 2025.

avy has no hooks or timers outside a jump, and it loads on first use.
Tested: `s` followed by a unique pattern jumped to it, and `d s`
deleted up to the target.

## Decision

Bind `s` to `evil-avy-goto-char-timer` in normal, visual and operator
state, with avy's defaults (0.5 s pause, home-row labels).

## Consequences

Vim's `s` (substitute a character) moves to `cl`. Modes that bind `s`,
such as magit and dired, keep their own key. As a motion the jump is
inclusive: `d s` deletes the target's first character too.
