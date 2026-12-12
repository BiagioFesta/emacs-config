# 11. Popper for popups, vterm for the terminal

Date: 2026-11-28

## Status

Accepted

## Context

Help, compilation, grep, xref and occur buffers opened in a bottom side
window through `display-buffer-alist`, and `q` killed them
(`quit-window-kill-buffer`). There was no way to hide a popup and bring
it back, to cycle popups, or to turn one into a normal window. Doom has
its own popup system; outside Doom, popper (GNU ELPA, by Karthik
Chikmagalur) is the common choice. shackle and popwin are no longer
maintained.

For the terminal, vterm (libvterm) is the fastest; Eat is pure elisp and
about 1.5x slower; eshell is not a real terminal. vterm is only on
MELPA and compiles a module on first use.

Found while testing:

- popper promotes and demotes through `quit-window`, so with
  `quit-window-kill-buffer` it killed the buffer it was moving.
- With placement left to `display-buffer-alist`, a promoted popup
  still matched the rule and went back to the bottom. popper's own
  placement skips promoted buffers.
- popper matches major modes exactly, so `grep-mode` did not match
  `compilation-mode`.
- vterm displays its buffer before turning on `vterm-mode`, so only its
  name identifies it at that point.

Measured: startup is unchanged (0.111 s median with and without
popper); popper's window-change hook costs 0.003 ms per run. The vterm
module builds in about 6 s with Homebrew's libvterm.

## Decision

- popper places popups (`popper-display-popup-at-bottom`, which does not
  select the window), replacing the `display-buffer-alist` rule. Popups
  are buffers derived from help, compilation, xref and occur modes,
  `*Warnings*`, `*Backtrace*` and vterm buffers. They are grouped per
  perspective.
- Keep `q` killing a popup; popper's toggle only hides it. An advice
  turns off `quit-window-kill-buffer` while popper promotes or demotes.
- Use vterm, with one terminal per project at its root (`SPC o t`) and
  a new one in the current folder (`SPC o T`). Compile the module
  without asking.

## Consequences

Popup windows size to their content, between a sixth and a third of the
frame. Using vterm needs cmake, libtool and libvterm on each machine;
each vterm upgrade rebuilds the module.
