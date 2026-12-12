# 23. One key to change window

Date: 2026-12-02

## Status

Accepted

## Context

Moving to another window took one of several keys: `SPC w h/j/k/l` by
direction, `SPC w a` then a digit (ace-window), `M-o`, and `SPC w w`
for the next window in order. The user wants one action that picks the
best way by itself, and plain keys over chords.

Three styles were tried in a throwaway config, cycled with `F5`:

- **ace-window on `SPC w w`** with home-row labels. With two windows it
  switches at once; with more, each window shows a letter. Doom binds
  `SPC w w` the same way.
- **Numbered windows** (winum, as in Spacemacs): `SPC 1`…`SPC 9`, with
  the number in the mode line.
- **Direction chords** `C-h/j/k/l` (windmove), common in Vim setups.

## Decision

- `SPC w w` runs ace-window, in place of evil's next window.
  `SPC w a` is gone; `M-o` stays as a second binding.
- ace-window labels windows with `a s d f g h j k l`.
- No winum for now: it adds two packages (winum, last released in 2019,
  and dash), a hook on every window change and a mode-line segment.
- No direction chords: they are chords, and they hide `C-h` help and
  `C-l` recenter.

## Consequences

No new package, no recurring cost: ace-window loads on first use.
`SPC w h/j/k/l` still moves by direction, and `C-w w` still goes to the
next window.
