# 14. Hideshow folding and expreg selection

Date: 2026-11-28

## Status

Accepted

## Context

Emacs 31's hideshow folds tree-sitter blocks (the `list` thing) in
tree-sitter modes, and adds `hs-cycle`, `hs-toggle-all`, a hidden-line
count and fringe indicators. Evil's `z` fold keys drive hideshow
through `evil-fold-list`. This replaces packages such as origami and
treesit-fold.

expreg (GNU ELPA) grows the region by syntax nodes, using tree-sitter
where available and syntax tables elsewhere; it replaced expand-region
in Emacs Redux's 2026 setup. Doom grows the selection with `v` in
visual state.

Measured on the reference machine, in C files:

- Turning on `hs-minor-mode` costs nothing measurable: scrolling 100
  screens of a 3.5 MB file takes 0.20 s with and without it, and
  opening every file of this repository takes the same time.
- Fringe indicators (`hs-show-indicators`) make scrolling a 1 MB file
  3.4x slower (0.67 s against 0.20 s) and `j` moves 12% slower. They
  are off by default above 2 MB.
- `za` takes 0.2 ms. Closing all folds takes 0.56 s for 2,500
  functions (235 KB) and 3.4 s for 15,000 (1.4 MB).

## Decision

- Turn on `hs-minor-mode` in every programming mode, without indicators
  or line counts.
- Use expreg: in visual state `v` grows and `V` shrinks the selection.

## Consequences

`zm` is slow in large files. In visual state, `v` and `V` no longer
leave visual state or switch to line selection; `V` from normal state
still starts line selection.
