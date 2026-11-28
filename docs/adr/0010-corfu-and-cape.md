# 10. Corfu and cape for in-buffer completion

Date: 2026-11-28

## Status

Accepted

## Context

Completion in buffers goes through `completion-at-point-functions`
(capfs). Eglot and the Emacs Lisp mode provide capfs; the default UI is
the `*Completions*` buffer. Current configs (Doom, Prot, Bedrock,
Emacs Redux) use corfu for the popup and cape for extra capfs; company
is now the minority choice. Corfu and cape are on GNU ELPA, by the
author of vertico and consult. Emacs 31's text-terminal child frames
let corfu work in the terminal without corfu-terminal, and Emacs 31
provides `compat`.

Measured on the reference machine:

- `global-corfu-mode` at `after-init` loads corfu at startup and
  adds at most 1 ms (0.109 s median with and without it).
- The auto-completion check after each command costs 0.002 ms.
- The completion query runs after a 0.2 s pause, and new input
  interrupts it. In C files, `cape-dabbrev` takes 1 ms at 100 KB, 12 ms
  at 1 MB and 25 ms at 3.5 MB; `cape-keyword` takes 0.02 ms.
- Emacs 30+ completes dictionary words in text modes through ispell,
  which starts a `look` process for each new prefix.

## Decision

- Use corfu with the automatic popup (`corfu-auto`, default delay and
  prefix), with corfu-popupinfo for documentation and corfu-history
  for ordering, saved by savehist.
- Add three cape capfs to every buffer, in this order: `cape-file`,
  `cape-keyword`, `cape-dabbrev`.
- Turn off ispell word completion in text modes. A later layer will
  bring suggestions and checking for prose.
- `tab-always-indent` is `complete`: TAB indents, then completes.
- Bind `corfu-insert-separator` to `C-SPC`, because `M-SPC` is the
  leader in insert state.

## Consequences

A popup appears while typing in every buffer with a capf. In large
files a pause can cost up to about 25 ms of word scanning, and typing
interrupts it. Keywords match before buffer words, so in buffers
without eglot a keyword prefix hides buffer words with the same prefix.
