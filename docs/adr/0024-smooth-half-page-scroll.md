# 24. Smooth half-page scroll on plain keys

Date: 2026-12-02

## Status

Accepted

## Context

Skimming a file is frequent, and evil scrolls half a page only with the
chords `C-d` / `C-u`. The jump is instant, so the eye loses its place.
In normal state `+` only repeats `j`, landing on the first non-blank
character, and `_` mostly does what `^` does.

Variants were tried in throwaway configs, cycled with `F5`:

- instant scroll on `RET` / `Backspace`, with and without animation;
- an animation written for this config (about 40 lines on top of
  `pixel-scroll-precision-interpolate`): exact on wrapped lines, but
  code to maintain;
- [scroll-on-jump](https://codeberg.org/ideasman42/emacs-scroll-on-jump),
  which animates evil's own scroll; the Emacs counterpart of Vim's
  vim-smoothie and Neovim's neoscroll;
- three cursor placements: keep its row, centre it after each scroll,
  or always centre it (Vim's `scrolloff=999`).

The built-in `pixel-scroll-precision-interpolate-page` animates only
full pages and leaves the cursor at the window's edge.

## Decision

- `+` / `_` and `C-d` / `C-u` run evil's half-page scroll,
  animated by scroll-on-jump (`scroll-on-jump-duration` 0.1 s), in
  normal and motion states.
- After each scroll the cursor moves to the middle of the window.
- scroll-on-jump loads on the first scroll, through its public
  `scroll-on-jump-with-scroll-interactive`; no advice on evil.
- `RET` and `Backspace` keep evil's meaning. They scrolled at first,
  but `RET` means "act on this" in many modes (links, tables, search,
  agent-shell), and a global evil binding wins over a mode's own keys,
  so each mode needed an exception. `J` / `K` were also considered:
  `J` (join lines) is used often, and eglot binds `K` to documentation.
- `_` rather than `-`: `+` needs Shift, and `_` is Shift on the same
  key as `-`, so both scroll keys are shifted. `=` / `-` would avoid
  Shift but lose the `=` indent operator.

## Consequences

A package and a few lines instead of our own animation. On wrapped
lines evil's scroll can move a line or two more than half a window;
centring the cursor hides it. `+` / `_` lose their line motions, which
`j` and `^` already cover; `-` keeps evil's. Modes that bind `+` or `_`
themselves (magit's `_` reverts) keep them.
